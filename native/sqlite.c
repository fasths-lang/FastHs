// Single-owner SQLite connection, one live forward cursor per connection.
#include <ctype.h>
#include <errno.h>
#include <sqlite3.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>

typedef int64_t I;
#define CACHE_SIZE 8
typedef struct {
    sqlite3 *db;
    sqlite3_stmt *stmt;
    sqlite3_stmt *cache[CACHE_SIZE];
    int row, victim, error;
} SQLite;

I fhs_sqlite_open(const char *path, I ms) {
    if (ms < 0 || ms > INT32_MAX)
        return -EINVAL;
    SQLite *c = calloc(1, sizeof *c);
    if (!c)
        return -ENOMEM;
    int rc = sqlite3_open_v2(
        path, &c->db, SQLITE_OPEN_READWRITE | SQLITE_OPEN_CREATE | SQLITE_OPEN_NOMUTEX, NULL);
    if (!rc)
        rc = sqlite3_busy_timeout(c->db, ms);
    if (!rc)
        rc = sqlite3_exec(c->db,
                          "PRAGMA journal_mode=WAL;PRAGMA synchronous=FULL;PRAGMA foreign_keys=ON",
                          NULL, NULL, NULL);
    if (!rc)
        rc = sqlite3_prepare_v2(c->db, "PRAGMA journal_mode", -1, &c->stmt, NULL);
    if (!rc) {
        const unsigned char *mode =
            sqlite3_step(c->stmt) == SQLITE_ROW ? sqlite3_column_text(c->stmt, 0) : NULL;
        if (!mode || strcmp((const char *)mode, "wal"))
            rc = SQLITE_CANTOPEN;
    }
    sqlite3_finalize(c->stmt);
    c->stmt = NULL;
    if (!rc)
        return (I)c;
    sqlite3_close(c->db);
    free(c);
    return -rc;
}
// A cached statement is owned by exactly one slot. stmt borrows that slot
// only while binding, stepping, or exposing one live row.
static int reset_cursor(SQLite *c) {
    if (!c->stmt)
        return SQLITE_OK;
    int rc = sqlite3_reset(c->stmt);
    int clear = sqlite3_clear_bindings(c->stmt);
    c->stmt = NULL;
    c->row = 0;
    return rc ? rc : clear;
}

static I failure(SQLite *c, int rc) {
    // Reset and clear can change the connection's extended error code.
    int code = sqlite3_extended_errcode(c->db);
    c->error = (code & 255) == rc ? code : rc;
    reset_cursor(c);
    return -rc;
}

static int prepare(SQLite *c, const char *sql) {
    for (int i = 0; i < CACHE_SIZE; i++) {
        sqlite3_stmt *stmt = c->cache[i];
        if (stmt && !strcmp(sqlite3_sql(stmt), sql)) {
            c->stmt = stmt;
            return SQLITE_OK;
        }
    }
    sqlite3_stmt *stmt = NULL;
    const char *tail;
    int rc = sqlite3_prepare_v2(c->db, sql, -1, &stmt, &tail);
    if (rc)
        return rc;
    while (*tail && isspace((unsigned char)*tail))
        tail++;
    if (*tail || !stmt) {
        sqlite3_finalize(stmt);
        return SQLITE_MISUSE;
    }
    sqlite3_finalize(c->cache[c->victim]);
    c->cache[c->victim] = c->stmt = stmt;
    c->victim = (c->victim + 1) % CACHE_SIZE;
    return SQLITE_OK;
}

static I advance(SQLite *c) {
    int rc = sqlite3_step(c->stmt);
    if (rc == SQLITE_ROW) {
        c->row = 1;
        return 1;
    }
    if (rc != SQLITE_DONE)
        return failure(c, rc);
    rc = reset_cursor(c);
    return rc ? failure(c, rc) : 0;
}

// Parameter triples from Database.SQLite are (tag, integer or pointer, bytes).
// SQLITE_TRANSIENT detaches all byte values from the caller's region.
static int bind_typed(sqlite3_stmt *stmt, int i, const I *arg) {
    if (arg[2] < 0 || arg[2] > INT32_MAX)
        return SQLITE_TOOBIG;
    switch (arg[0]) {
    case 0:
        return sqlite3_bind_null(stmt, i);
    case 1:
        return sqlite3_bind_int64(stmt, i, arg[1]);
    case 2:
        return sqlite3_bind_text(stmt, i, (const char *)arg[1], arg[2], SQLITE_TRANSIENT);
    case 3:
        return sqlite3_bind_blob(stmt, i, (const void *)arg[1], arg[2], SQLITE_TRANSIENT);
    default:
        return SQLITE_MISUSE;
    }
}

I fhs_sqlite_execute(I h, const char *sql, I n, I argv, I typed) {
    SQLite *c = (SQLite *)h;
    if (!c)
        return -EBADF;
    c->error = SQLITE_OK;
    int rc = reset_cursor(c);
    if (!rc)
        rc = prepare(c, sql);
    if (!rc && (n < 0 || n > 65535 || n != sqlite3_bind_parameter_count(c->stmt)))
        rc = SQLITE_MISUSE;
    for (int i = 0; !rc && i < n; i++) {
        if (typed)
            rc = bind_typed(c->stmt, i + 1, (const I *)argv + 3 * i);
        else {
            const char *s = ((const char **)argv)[i];
            rc = s ? sqlite3_bind_text(c->stmt, i + 1, s, -1, SQLITE_TRANSIENT)
                   : sqlite3_bind_null(c->stmt, i + 1);
        }
    }
    return rc ? failure(c, rc) : advance(c);
}
I fhs_sqlite_extended_errcode(I h) { return h ? ((SQLite *)h)->error : -EBADF; }
I fhs_sqlite_changes(I h) { return h ? sqlite3_changes(((SQLite *)h)->db) : -EBADF; }
I fhs_sqlite_next(I h) {
    SQLite *c = (SQLite *)h;
    return c && c->row ? advance(c) : -SQLITE_MISUSE;
}
I fhs_sqlite_column(I h, I col, I addr, I cap) {
    SQLite *c = (SQLite *)h;
    if (!c || !c->row || col < 0 || col >= sqlite3_column_count(c->stmt))
        return -EINVAL;
    int type = sqlite3_column_type(c->stmt, col);
    if (type == SQLITE_NULL)
        return -ENODATA;
    const void *p = type == SQLITE_BLOB ? sqlite3_column_blob(c->stmt, col)
                                        : sqlite3_column_text(c->stmt, col);
    // SQLite returns NULL for an empty blob. Check the connection error
    // immediately, before another SQLite call can replace it.
    if (!p)
        return type == SQLITE_BLOB && sqlite3_errcode(c->db) != SQLITE_NOMEM ? 0 : -ENOMEM;
    int n = sqlite3_column_bytes(c->stmt, col);
    if (n > cap)
        return -EMSGSIZE;
    if (n)
        memcpy((void *)addr, p, n);
    return n;
}
I fhs_sqlite_close(I h) {
    SQLite *c = (SQLite *)h;
    if (!c)
        return -EBADF;
    int rc = reset_cursor(c);
    for (int i = 0; i < CACHE_SIZE; i++)
        sqlite3_finalize(c->cache[i]);
    int closed = sqlite3_close(c->db);
    if (!rc)
        rc = closed;
    free(c);
    return -rc;
}
