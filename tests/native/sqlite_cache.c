// Link-time counter, separate from the verified adapter. Repeated statements
// must reuse the prepared object, including after cursor abandonment.
#include <assert.h>
#include <sqlite3.h>
#include <stdint.h>
#include <stdio.h>

typedef int64_t I;
extern I fhs_sqlite_open(const char *, I);
extern I fhs_sqlite_execute(I, const char *, I, I, I);
extern I fhs_sqlite_close(I);

static int calls;
int __real_sqlite3_prepare_v2(sqlite3 *, const char *, int, sqlite3_stmt **, const char **);
int __wrap_sqlite3_prepare_v2(sqlite3 *db, const char *sql, int size,
                              sqlite3_stmt **stmt, const char **tail) {
    calls++;
    return __real_sqlite3_prepare_v2(db, sql, size, stmt, tail);
}

int main(void) {
    I h = fhs_sqlite_open("cache.db", 1000);
    assert(h > 0);
    assert(fhs_sqlite_execute(h, "create table t(v text)", 0, 0, 0) == 0);
    assert(fhs_sqlite_execute(h, "begin immediate", 0, 0, 0) == 0);
    const char *arg = "value";
    calls = 0;
    for (int i = 0; i < 64; i++)
        assert(fhs_sqlite_execute(h, "insert into t values(?)", 1, (I)&arg, 0) == 0);
    assert(calls == 1);
    assert(fhs_sqlite_execute(h, "commit", 0, 0, 0) == 0);
    calls = 0;
    for (int i = 0; i < 64; i++)
        assert(fhs_sqlite_execute(h, "select ?", 1, (I)&arg, 0) == 1);
    assert(calls == 1);
    // Whitespace after the first semicolon must never mask another statement.
    assert(fhs_sqlite_execute(h, "select ?; select 2", 1, (I)&arg, 0) == -SQLITE_MISUSE);
    for (int i = 0; i < 8; i++) {
        char sql[32];
        snprintf(sql, sizeof sql, "select %d", i);
        assert(fhs_sqlite_execute(h, sql, 0, 0, 0) == 1);
    }
    calls = 0;
    assert(fhs_sqlite_execute(h, "select ?", 1, (I)&arg, 0) == 1);
    assert(calls == 1);
    assert(fhs_sqlite_close(h) == 0);
}
