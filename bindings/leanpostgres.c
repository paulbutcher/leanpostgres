/*
 * Copyright (c) 2026 Paul Butcher. All rights reserved.
 * Released under Apache 2.0 license as described in the file LICENSE.
 */
#include <lean/lean.h>
#include <libpq-fe.h>
#include <errno.h>
#include <poll.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

static lean_external_class *g_pg_conn_class = NULL;
static lean_external_class *g_pg_result_class = NULL;

static void pg_conn_finalize(void *conn) {
    PQfinish((PGconn *)conn);
}

static void pg_conn_foreach(void *mod, b_lean_obj_arg fn) {
    (void)mod;
    (void)fn;
}

static void pg_result_finalize(void *result) {
    PQclear((PGresult *)result);
}

static void pg_result_foreach(void *mod, b_lean_obj_arg fn) {
    (void)mod;
    (void)fn;
}

LEAN_EXPORT lean_object *leanpostgres_initialize() {
    g_pg_conn_class = lean_register_external_class(pg_conn_finalize, pg_conn_foreach);
    g_pg_result_class = lean_register_external_class(pg_result_finalize, pg_result_foreach);
    return lean_io_result_mk_ok(lean_box(0));
}

// Returns `Except.error` of a `Postgres.Error`, whose fields are set in the order the structure
// declares them. Formatting it as an `IO.Error` is left to Lean, so the encoding
// `Error.ofIOError?` reverses has a single implementation.
static lean_object *leanpostgres_mk_error(const char *sqlstate, const char *constraint, const char *message) {
    lean_object *constraint_obj = lean_box(0);
    if (constraint != NULL && constraint[0] != '\0') {
        constraint_obj = lean_alloc_ctor(1, 1, 0);
        lean_ctor_set(constraint_obj, 0, lean_mk_string(constraint));
    }
    lean_object *error = lean_alloc_ctor(0, 3, 0);
    lean_ctor_set(error, 0, lean_mk_string(sqlstate != NULL ? sqlstate : ""));
    lean_ctor_set(error, 1, lean_mk_string(message != NULL ? message : ""));
    lean_ctor_set(error, 2, constraint_obj);
    lean_object *except = lean_alloc_ctor(0, 1, 0);
    lean_ctor_set(except, 0, error);
    return lean_io_result_mk_ok(except);
}

static lean_object *leanpostgres_mk_ok(lean_object *value) {
    lean_object *except = lean_alloc_ctor(1, 1, 0);
    lean_ctor_set(except, 0, value);
    return lean_io_result_mk_ok(except);
}

// Consumes `result`, which is NULL when libpq could not send the command at all. libpq has no
// SQLSTATE for a connection that has gone, so `08006` (connection_failure) stands in for one.
static lean_object *leanpostgres_result_error(PGconn *conn, PGresult *result) {
    const char *sqlstate = result != NULL ? PQresultErrorField(result, PG_DIAG_SQLSTATE) : NULL;
    const char *constraint = result != NULL ? PQresultErrorField(result, PG_DIAG_CONSTRAINT_NAME) : NULL;
    const char *message = result != NULL ? PQresultErrorMessage(result) : "";
    if (message[0] == '\0') message = PQerrorMessage(conn);
    if ((sqlstate == NULL || sqlstate[0] == '\0') && PQstatus(conn) == CONNECTION_BAD) sqlstate = "08006";
    lean_object *err = leanpostgres_mk_error(sqlstate, constraint, message);
    PQclear(result);
    return err;
}

// libpq reads text up to the first NUL, so a Lean string containing one would arrive truncated.
// The Lean callers reject these first; this keeps a missed check from truncating silently.
static int leanpostgres_has_nul(b_lean_obj_arg s) {
    return strlen(lean_string_cstr(s)) != lean_string_size(s) - 1;
}

static lean_object *leanpostgres_nul_error(const char *what) {
    char message[96];
    snprintf(message, sizeof(message), "%s contains U+0000, which Postgres text cannot hold", what);
    return leanpostgres_mk_error("22021", NULL, message);
}

LEAN_EXPORT lean_object *leanpostgres_open(lean_object *conninfo) {
    if (leanpostgres_has_nul(conninfo)) {
        lean_dec(conninfo);
        return leanpostgres_nul_error("connection string");
    }
    // `conninfo` is expanded in place of `dbname`, and a keyword after it overrides whatever it set,
    // so the encoding is UTF-8, which Lean strings are, whatever the caller or database asks for.
    // Sent at startup, it is the session default, which `RESET ALL` returns to.
    const char *keywords[] = {"dbname", "client_encoding", NULL};
    const char *values[] = {lean_string_cstr(conninfo), "UTF8", NULL};
    PGconn *conn = PQconnectdbParams(keywords, values, 1);
    lean_dec(conninfo);
    if (PQstatus(conn) != CONNECTION_OK) {
        lean_object *err = leanpostgres_mk_error("", NULL, PQerrorMessage(conn));
        PQfinish(conn);
        return err;
    }
    return leanpostgres_mk_ok(lean_alloc_external(g_pg_conn_class, conn));
}

static void pg_discard_notice(void *arg, const char *message) {
    (void)arg;
    (void)message;
}

// Answers whether `conn` is still usable, without sending anything to the server.
//
// A healthy idle connection has nothing waiting on its socket, so this costs one non-blocking
// poll. A connection whose backend has gone has bytes waiting, and reading them is what reveals
// it: libpq reads the server's FATAL message first and reports success, and only the read after
// that reports end of file. A single `PQconsumeInput` therefore always concludes the connection is
// healthy, which is why this drains in a loop.
//
// Notices are discarded while draining, because the FATAL consumed here would otherwise be printed
// to the process's stderr by libpq's default handler, letting a silent check write to the
// application's output.
//
// Only a connection the far end has closed can be found this way. A flow silently dropped in the
// network leaves the socket indistinguishable from an idle healthy one, and nothing local can tell
// them apart.
LEAN_EXPORT lean_object *leanpostgres_is_live(b_lean_obj_arg conn_obj) {
    PGconn *conn = (PGconn *)lean_get_external_data(conn_obj);
    if (PQstatus(conn) != CONNECTION_OK) return lean_io_result_mk_ok(lean_box(0));

    int fd = PQsocket(conn);
    if (fd < 0) return lean_io_result_mk_ok(lean_box(0));

    PQnoticeProcessor previous = PQsetNoticeProcessor(conn, pg_discard_notice, NULL);
    int live = 1;
    for (;;) {
        struct pollfd pfd;
        pfd.fd = fd;
        pfd.events = POLLIN;
        pfd.revents = 0;
        int ready = poll(&pfd, 1, 0);
        if (ready < 0) {
            if (errno == EINTR) continue;
            live = 0;
            break;
        }
        if (ready == 0) break;
        if (PQconsumeInput(conn) == 0 || PQstatus(conn) != CONNECTION_OK) {
            live = 0;
            break;
        }
    }
    PQsetNoticeProcessor(conn, previous, NULL);
    return lean_io_result_mk_ok(lean_box(live));
}

// `conn` is borrowed; `sql` and `params` are consumed. Each element of `params` is an
// `Option String`: `none` (a scalar) becomes a NULL parameter, `some s` becomes `s`'s text.
// Always runs through `PQexecParams` with null type/format arrays, i.e. text in, text out,
// per the design's text-only wire format.
LEAN_EXPORT lean_object *leanpostgres_exec_params(b_lean_obj_arg conn_obj, lean_object *sql, lean_object *params) {
    PGconn *conn = (PGconn *)lean_get_external_data(conn_obj);
    size_t nparams = lean_array_size(params);
    const char *nul_in = leanpostgres_has_nul(sql) ? "SQL text" : NULL;
    for (size_t i = 0; nul_in == NULL && i < nparams; i++) {
        lean_object *opt = lean_array_get_core(params, i);
        if (!lean_is_scalar(opt) && leanpostgres_has_nul(lean_ctor_get(opt, 0))) nul_in = "a parameter";
    }
    if (nul_in != NULL) {
        lean_dec(sql);
        lean_dec(params);
        return leanpostgres_nul_error(nul_in);
    }

    const char *sql_str = lean_string_cstr(sql);
    const char **values = NULL;
    if (nparams > 0) {
        values = malloc(sizeof(char *) * nparams);
        if (values == NULL) {
            lean_dec(sql);
            lean_dec(params);
            return leanpostgres_mk_error("53200", NULL, "out of memory");
        }
        for (size_t i = 0; i < nparams; i++) {
            lean_object *opt = lean_array_get_core(params, i);
            values[i] = lean_is_scalar(opt) ? NULL : lean_string_cstr(lean_ctor_get(opt, 0));
        }
    }

    PGresult *result = PQexecParams(conn, sql_str, (int)nparams, NULL, values, NULL, NULL, 0);

    free(values);
    lean_dec(sql);
    lean_dec(params);

    ExecStatusType status = PQresultStatus(result);
    if (status != PGRES_TUPLES_OK && status != PGRES_COMMAND_OK) return leanpostgres_result_error(conn, result);

    return leanpostgres_mk_ok(lean_alloc_external(g_pg_result_class, result));
}

// `conn` is borrowed; `sql` is consumed. Runs through `PQexec`'s simple query protocol, which
// unlike `PQexecParams` accepts any number of `;`-separated statements. `PQexec` returns the
// final statement's result, or the first error, so checking that one result covers the whole
// script.
LEAN_EXPORT lean_object *leanpostgres_exec_script(b_lean_obj_arg conn_obj, lean_object *sql) {
    PGconn *conn = (PGconn *)lean_get_external_data(conn_obj);
    if (leanpostgres_has_nul(sql)) {
        lean_dec(sql);
        return leanpostgres_nul_error("SQL text");
    }
    PGresult *result = PQexec(conn, lean_string_cstr(sql));
    lean_dec(sql);

    ExecStatusType status = PQresultStatus(result);
    if (status != PGRES_TUPLES_OK && status != PGRES_COMMAND_OK) return leanpostgres_result_error(conn, result);

    PQclear(result);
    return leanpostgres_mk_ok(lean_box(0));
}

LEAN_EXPORT int32_t leanpostgres_ntuples(b_lean_obj_arg result) {
    return (int32_t)PQntuples((const PGresult *)lean_get_external_data(result));
}

LEAN_EXPORT int32_t leanpostgres_nfields(b_lean_obj_arg result) {
    return (int32_t)PQnfields((const PGresult *)lean_get_external_data(result));
}

// Bounds are checked in Lean first; this turns a missed check into an error rather than a crash.
// Not built with `leanpostgres_mk_error`, because it is not a Postgres error.
LEAN_EXPORT lean_object *leanpostgres_getvalue(b_lean_obj_arg result, int32_t row, int32_t col) {
    const char *value = PQgetvalue((const PGresult *)lean_get_external_data(result), (int)row, (int)col);
    if (value == NULL) {
        return lean_io_result_mk_error(lean_mk_io_user_error(lean_mk_string("row or column out of range")));
    }
    return lean_io_result_mk_ok(lean_mk_string(value));
}

LEAN_EXPORT uint8_t leanpostgres_getisnull(b_lean_obj_arg result, int32_t row, int32_t col) {
    return PQgetisnull((const PGresult *)lean_get_external_data(result), (int)row, (int)col) != 0;
}

LEAN_EXPORT lean_object *leanpostgres_fname(b_lean_obj_arg result, int32_t col) {
    const char *name = PQfname((PGresult *)lean_get_external_data(result), (int)col);
    return lean_io_result_mk_ok(lean_mk_string(name != NULL ? name : ""));
}

// The command tag of the most recently executed command (e.g. "SELECT", "INSERT 0 3"). Empty for
// a `PGresult` that was never assigned one (shouldn't occur for anything `exec_params` returns).
LEAN_EXPORT lean_object *leanpostgres_cmd_status(b_lean_obj_arg result) {
    const char *status = PQcmdStatus((PGresult *)lean_get_external_data(result));
    return lean_io_result_mk_ok(lean_mk_string(status != NULL ? status : ""));
}

// The number of rows affected by INSERT/UPDATE/DELETE/MOVE/FETCH/COPY, as decimal text; empty if
// the command doesn't produce one (e.g. SELECT, DDL).
LEAN_EXPORT lean_object *leanpostgres_cmd_tuples(b_lean_obj_arg result) {
    const char *tuples = PQcmdTuples((PGresult *)lean_get_external_data(result));
    return lean_io_result_mk_ok(lean_mk_string(tuples != NULL ? tuples : ""));
}

// The OID of the table a result column directly references, or 0 (InvalidOid) if it's a computed
// expression rather than a direct table-column reference.
LEAN_EXPORT uint32_t leanpostgres_ftable(b_lean_obj_arg result, int32_t col) {
    return (uint32_t)PQftable((PGresult *)lean_get_external_data(result), (int)col);
}

// The attribute (column) number within the table `leanpostgres_ftable` identifies, or 0 if none.
LEAN_EXPORT int32_t leanpostgres_ftablecol(b_lean_obj_arg result, int32_t col) {
    return (int32_t)PQftablecol((PGresult *)lean_get_external_data(result), (int)col);
}

LEAN_EXPORT lean_object *leanpostgres_db(b_lean_obj_arg conn) {
    const char *db = PQdb((PGconn *)lean_get_external_data(conn));
    return lean_io_result_mk_ok(lean_mk_string(db != NULL ? db : ""));
}
