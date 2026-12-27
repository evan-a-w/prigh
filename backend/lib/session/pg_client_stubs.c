#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <libpq-fe.h>
#include <caml/alloc.h>
#include <caml/custom.h>
#include <caml/fail.h>
#include <caml/memory.h>
#include <caml/threads.h>

#define Connection(v) (*(PGconn **)Data_custom_val(v))

static void finish(value v)
{
    if (Connection(v)) PQfinish(Connection(v));
    Connection(v) = NULL;
}

static struct custom_operations connection_ops = {
    .identifier = "prigh.pg_connection",
    .finalize = finish
};

CAMLprim value prigh_pg_close(value v)
{
    CAMLparam1(v);
    PGconn *conn = Connection(v);
    Connection(v) = NULL;
    caml_enter_blocking_section();
    PQfinish(conn);
    caml_leave_blocking_section();
    CAMLreturn(Val_unit);
}

static void ignore_notice(void *arg, const char *msg)
{
    (void)arg;
    (void)msg;
}

CAMLprim value prigh_pg_connect(value info)
{
    CAMLparam1(info);
    CAMLlocal1(v);
    v = caml_alloc_custom(&connection_ops, sizeof(PGconn *), 0, 1);
    Connection(v) = NULL;
    char *copy = strdup(String_val(info));
    if (!copy) caml_raise_out_of_memory();
    const char *keys[] = {"dbname", "connect_timeout", "keepalives_idle",
                          "keepalives_interval", "keepalives_count",
                          "tcp_user_timeout", NULL};
    const char *values[] = {copy, "5", "30", "5", "3", "45000", NULL};
    caml_enter_blocking_section();
    PGconn *conn = PQconnectdbParams(keys, values, 1);
    free(copy);
    if (conn && PQstatus(conn) == CONNECTION_OK) {
        PQsetNoticeProcessor(conn, ignore_notice, NULL);
        PGresult *setup = PQexec(conn, "SET statement_timeout = 30000");
        if (!setup || PQresultStatus(setup) != PGRES_COMMAND_OK) {
            PQfinish(conn);
            conn = NULL;
        }
        PQclear(setup);
    } else {
        if (conn) PQfinish(conn);
        conn = NULL;
    }
    caml_leave_blocking_section();
    if (!conn)
        caml_failwith("PostgreSQL connection failed. Check the connection settings and server availability.");
    Connection(v) = conn;
    CAMLreturn(v);
}

CAMLprim value prigh_pg_execute(value v, value sql, value params)
{
    CAMLparam3(v, sql, params);
    CAMLlocal5(rows, row, cell, str, cons);
    PGconn *conn = Connection(v);
    mlsize_t n = Wosize_val(params);
    if (n > 65535) caml_failwith("Too many PostgreSQL parameters");
    /* The GC can move any OCaml value while libpq waits for the server. */
    char **args = calloc(n + 1, sizeof(char *));
    if (!args) caml_raise_out_of_memory();
    for (mlsize_t i = 0; i <= n; ++i) {
        args[i] = strdup(String_val(i == n ? sql : Field(params, i)));
        if (!args[i]) {
            while (i) free(args[--i]);
            free(args);
            caml_raise_out_of_memory();
        }
    }
    caml_enter_blocking_section();
    PGresult *res = PQexecParams(conn, args[n], n, NULL,
                                 (const char *const *)args, NULL, NULL, 0);
    for (mlsize_t i = 0; i <= n; ++i) free(args[i]);
    free(args);
    caml_leave_blocking_section();
    if (!res || (PQresultStatus(res) != PGRES_TUPLES_OK &&
                 PQresultStatus(res) != PGRES_COMMAND_OK)) {
        /* Server diagnostics can contain session contents or credentials. */
        const char *code = res ? PQresultErrorField(res, PG_DIAG_SQLSTATE) : NULL;
        char message[128];
        snprintf(message, sizeof message,
                 "PostgreSQL statement failed (%s). Check the server logs.",
                 code ? code : "connection error");
        PQclear(res);
        caml_failwith(message);
    }
    rows = Val_emptylist;
    for (int i = PQntuples(res) - 1; i >= 0; --i) {
        row = Val_emptylist;
        for (int j = PQnfields(res) - 1; j >= 0; --j) {
            cell = Val_none;
            if (!PQgetisnull(res, i, j)) {
                str = caml_copy_string(PQgetvalue(res, i, j));
                cell = caml_alloc_some(str);
            }
            cons = caml_alloc_2(0, cell, row);
            row = cons;
        }
        cons = caml_alloc_2(0, row, rows);
        rows = cons;
    }
    PQclear(res);
    CAMLreturn(rows);
}
