// Single-owner SQLite connection, one live forward cursor per connection.
#include <ctype.h>
#include <errno.h>
#include <sqlite3.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>

typedef int64_t I;
typedef struct {
    sqlite3 *db;
    sqlite3_stmt *stmt;
    int row;
} SQLite;

static void clear(SQLite *c) {
    sqlite3_finalize(c->stmt);
    c->stmt = NULL;
    c->row = 0;
}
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
    clear(c);
    if (!rc)
        return (I)c;
    sqlite3_close(c->db);
    free(c);
    return -rc;
}
static I advance(SQLite *c) {
    int rc = sqlite3_step(c->stmt);
    if (rc == SQLITE_ROW) {
        c->row = 1;
        return 1;
    }
    clear(c);
    return rc == SQLITE_DONE ? 0 : -rc;
}
I fhs_sqlite_execute(I h, const char *sql, I n, I argv) {
    SQLite *c = (SQLite *)h;
    if (!c)
        return -EBADF;
    clear(c);
    const char *tail = NULL;
    int rc = sqlite3_prepare_v2(c->db, sql, -1, &c->stmt, &tail);
    if (!rc) {
        while (*tail && isspace((unsigned char)*tail))
            tail++;
        if (*tail || !c->stmt || n != sqlite3_bind_parameter_count(c->stmt))
            rc = SQLITE_MISUSE;
    }
    for (int i = 0; !rc && i < n; i++)
        rc = sqlite3_bind_text(c->stmt, i + 1, ((char **)argv)[i], -1, SQLITE_TRANSIENT);
    if (rc) {
        clear(c);
        return -rc;
    }
    return advance(c);
}
I fhs_sqlite_next(I h) {
    SQLite *c = (SQLite *)h;
    return c && c->row ? advance(c) : -SQLITE_MISUSE;
}
I fhs_sqlite_column(I h, I col, I addr, I cap) {
    SQLite *c = (SQLite *)h;
    if (!c || !c->row || col < 0 || col >= sqlite3_column_count(c->stmt))
        return -EINVAL;
    if (sqlite3_column_type(c->stmt, col) == SQLITE_NULL)
        return -ENODATA;
    const void *p = sqlite3_column_text(c->stmt, col);
    if (!p)
        return -ENOMEM;
    int n = sqlite3_column_bytes(c->stmt, col);
    if (n > cap)
        return -EMSGSIZE;
    memcpy((void *)addr, p, n);
    return n;
}
I fhs_sqlite_close(I h) {
    SQLite *c = (SQLite *)h;
    if (!c)
        return -EBADF;
    clear(c);
    int rc = sqlite3_close(c->db);
    free(c);
    return -rc;
}
