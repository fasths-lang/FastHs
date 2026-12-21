// libpq owns connection and result memory. Never replay a statement on
// reconnect: the server may have committed before a lost response.
#include <errno.h>
#include <libpq-fe.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>

typedef int64_t I;
typedef struct {
    PGconn *db;
    PGresult *result;
} Pg;

I fhs_pg_connect(const char *info) {
    Pg *p = calloc(1, sizeof *p);
    if (!p)
        return -ENOMEM;
    p->db = PQconnectdb(info);
    if (!p->db || PQstatus(p->db) != CONNECTION_OK) {
        PQfinish(p->db);
        free(p);
        return -ECONNREFUSED;
    }
    return (I)p;
}
I fhs_pg_reset(I h) {
    Pg *p = (Pg *)h;
    if (!p)
        return -EBADF;
    PQclear(p->result);
    p->result = NULL;
    PQreset(p->db);
    return PQstatus(p->db) == CONNECTION_OK ? 0 : -ENOTCONN;
}
I fhs_pg_execute(I h, const char *sql, I n, I args) {
    Pg *p = (Pg *)h;
    if (!p)
        return -EBADF;
    PQclear(p->result);
    p->result = PQexecParams(p->db, sql, n, NULL, (const char *const *)args, NULL, NULL, 0);
    if (!p->result || PQstatus(p->db) != CONNECTION_OK)
        return -ENOTCONN;
    ExecStatusType st = PQresultStatus(p->result);
    if (st == PGRES_TUPLES_OK)
        return PQntuples(p->result);
    if (st == PGRES_COMMAND_OK)
        return 0;
    return -EIO;
}
I fhs_pg_commit(I h) {
    Pg *p = (Pg *)h;
    if (!p)
        return -EBADF;
    if (PQtransactionStatus(p->db) != PQTRANS_INTRANS)
        return -EINVAL;
    I rc = fhs_pg_execute(h, "COMMIT", 0, 0);
    if (rc != 0)
        return rc;
    return !strcmp(PQcmdStatus(p->result), "COMMIT") ? 0 : -EIO;
}
I fhs_pg_cell(I h, I row, I col, I addr, I cap) {
    Pg *p = (Pg *)h;
    if (!p || !p->result || row < 0 || row >= PQntuples(p->result) || col < 0 ||
        col >= PQnfields(p->result))
        return -EINVAL;
    if (PQgetisnull(p->result, row, col))
        return -ENODATA;
    int n = PQgetlength(p->result, row, col);
    if (n > cap)
        return -EMSGSIZE;
    memcpy((void *)addr, PQgetvalue(p->result, row, col), n);
    return n;
}
I fhs_pg_error(I h, I addr, I cap) {
    Pg *p = (Pg *)h;
    if (!p)
        return -EBADF;
    const char *msg = PQerrorMessage(p->db);
    size_t n = strlen(msg);
    if (n > (size_t)cap)
        return -EMSGSIZE;
    memcpy((void *)addr, msg, n);
    return n;
}
I fhs_pg_close(I h) {
    Pg *p = (Pg *)h;
    if (!p)
        return -EBADF;
    PQclear(p->result);
    PQfinish(p->db);
    free(p);
    return 0;
}

// One owner, exclusive generation-checked leases. Synchronous opening and
// replenishment belong to the connection supervisor, never to an event turn.
#include <time.h>
typedef struct {
    Pg pg;
    I id, end, start, duration;
    int running, committing;
} PgSlot;
typedef struct {
    I serial;
    int n, head;
    PgSlot slots[];
} PgPool;

static I pg_now(void) {
    struct timespec ts;
    if (clock_gettime(CLOCK_MONOTONIC, &ts)) return -1;
    return (I)ts.tv_sec * 1000000000 + ts.tv_nsec;
}
static void pg_drop(PgSlot *s) {
    PQclear(s->pg.result);
    PQfinish(s->pg.db);
    memset(s, 0, sizeof *s);
}
static PgSlot *pg_lease(I h, I id) {
    PgPool *p = (PgPool *)h;
    if (!p || id <= 0 || (id & 1023) >= p->n) return NULL;
    PgSlot *s = p->slots + (id & 1023);
    return s->id == id ? s : NULL;
}
I fhs_pool_close(I h) {
    PgPool *p = (PgPool *)h;
    if (!p) return -EBADF;
    for (int i = 0; i < p->n; ++i) pg_drop(&p->slots[i]);
    free(p);
    return 0;
}
I fhs_pool_fill(I h, const char *info) {
    PgPool *p = (PgPool *)h;
    if (!p) return -EBADF;
    for (int i = 0; i < p->n; ++i) {
        PgSlot *s = &p->slots[i];
        if (s->pg.db) continue;
        PGconn *db = PQconnectdb(info);
        if (!db || PQstatus(db) != CONNECTION_OK || PQsetnonblocking(db, 1)) {
            PQfinish(db);
            return -ECONNREFUSED;
        }
        s->pg.db = db;
    }
    return 0;
}
I fhs_pool_open(I n, const char *info) {
    if (n < 1 || n > 1024) return -EINVAL;
    PgPool *p = calloc(1, sizeof *p + n * sizeof(PgSlot));
    if (!p) return -ENOMEM;
    p->n = n;
    I rc = fhs_pool_fill((I)p, info);
    if (rc < 0) { fhs_pool_close((I)p); return rc; }
    return (I)p;
}
I fhs_pool_try(I h, I until) {
    PgPool *p = (PgPool *)h;
    if (!p) return -EBADF;
    I now = pg_now();
    if (now < 0 || now >= until) return -ETIMEDOUT;
    if (p->serial == (INT64_MAX >> 10)) return -EOVERFLOW;
    for (int i = 0; i < p->n; ++i) {
        int index = p->head;
        p->head = (index + 1) % p->n;
        PgSlot *s = p->slots + index;
        if (s->id || !s->pg.db) continue;
        s->id = (++p->serial << 10) | index;
        return s->id;
    }
    return -EAGAIN;
}
I fhs_pool_drop(I h, I id) {
    PgSlot *s = pg_lease(h, id);
    if (!s) return -ESTALE;
    I rc = s->running ? -EINPROGRESS : 0;
    pg_drop(s);
    return rc;
}

I fhs_pool_start(I h, I id, const char *sql, I n, I args, I budget) {
    PgSlot *s = pg_lease(h, id);
    if (!s) return -ESTALE;
    if (s->running) return -EBUSY;
    I now = pg_now();
    if (now < 0 || budget <= 0 || budget > INT64_MAX - now) return -EINVAL;
    PGconn *db = s->pg.db;
    s->committing = !sql;
    if (!sql && PQtransactionStatus(db) != PQTRANS_INTRANS) return -EINVAL;
    PQclear(s->pg.result);
    s->pg.result = NULL;
    s->end = now + budget;
    s->start = now;
    s->duration = 0;
    if (!PQsendQueryParams(db, sql ? sql : "COMMIT", n, NULL, (const char *const *)args,
                           NULL, NULL, 0)) {
        pg_drop(s);
        return -EINPROGRESS;
    }
    s->running = 1;
    return 0;
}
I fhs_pool_commit(I h, I id, I budget) {
    return fhs_pool_start(h, id, NULL, 0, 0, budget);
}

// Fully drain the extended-query exchange before making its single result
// visible. Never reuse a socket with COPY, lost responses or unread bytes.
I fhs_pool_poll(I h, I id) {
    PgSlot *s = pg_lease(h, id);
    if (!s) return -ESTALE;
    if (!s->running) return -EINVAL;
    PGconn *db = s->pg.db;
    for (;;) {
        I now = pg_now();
        if (now < 0 || now >= s->end) {
            pg_drop(s);
            return -ETIMEDOUT;
        }
        int flush = PQflush(db);
        if (flush < 0 || !PQconsumeInput(db)) goto lost;
        if (flush || PQisBusy(db)) return -EAGAIN;
        PGresult *result = PQgetResult(db);
        if (result) {
            ExecStatusType kind = PQresultStatus(result);
            if (s->pg.result || (kind != PGRES_TUPLES_OK && kind != PGRES_COMMAND_OK &&
                                 kind != PGRES_FATAL_ERROR && kind != PGRES_NONFATAL_ERROR)) {
                PQclear(result);
                goto lost;
            }
            s->pg.result = result;
            continue;
        }
        result = s->pg.result;
        if (!result || PQstatus(db) != CONNECTION_OK) goto lost;
        s->running = 0;
        s->duration = now - s->start;
        if (PQresultStatus(result) == PGRES_TUPLES_OK) return PQntuples(result);
        if (PQresultStatus(result) == PGRES_COMMAND_OK) {
            if (s->committing && strcmp(PQcmdStatus(result), "COMMIT")) goto lost;
            return 0;
        }
        if (!PQresultErrorField(result, PG_DIAG_SQLSTATE)) goto lost;
        return -EREMOTEIO;
    }
lost:
    pg_drop(s);
    return -EINPROGRESS;
}
I fhs_pool_status(I h, I id, I op) {
    PgSlot *s = pg_lease(h, id);
    if (!s) return -ESTALE;
    if (op == 0) return PQtransactionStatus(s->pg.db);
    if (op == 1) return s->duration;
    if (op == 2) return PQsocket(s->pg.db);
    if (op == 3) return PQflush(s->pg.db);
    return -EINVAL;
}
I fhs_pool_state(I h, I id, I addr, I cap) {
    PgSlot *s = pg_lease(h, id);
    if (!s) return -ESTALE;
    if (cap < 5 || s->running || !s->pg.result) return -EINVAL;
    const char *text = PQresultErrorField(s->pg.result, PG_DIAG_SQLSTATE);
    if (!text || strlen(text) != 5) return -ENODATA;
    memcpy((void *)addr, text, 5);
    return 5;
}
I fhs_pool_cell(I h, I id, I row, I col, I addr, I cap) {
    PgSlot *s = pg_lease(h, id);
    if (!s || s->running) return -ESTALE;
    return fhs_pg_cell((I)&s->pg, row, col, addr, cap);
}

// Only a confirmed DISCARD ALL outside a transaction can free this slot.
I fhs_pool_return(I h, I id) {
    PgSlot *s = pg_lease(h, id);
    if (!s) return -ESTALE;
    if (s->running || !s->pg.result || PQtransactionStatus(s->pg.db) != PQTRANS_IDLE ||
        PQresultStatus(s->pg.result) != PGRES_COMMAND_OK ||
        strcmp(PQcmdStatus(s->pg.result), "DISCARD ALL")) return -EBUSY;
    PQclear(s->pg.result);
    s->pg.result = NULL;
    s->duration = s->id = 0;
    return 0;
}
