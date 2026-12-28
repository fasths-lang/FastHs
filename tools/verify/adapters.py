"""Optional Linux adapters. Only calls originating in their own stack
records may cross these additional system-library boundaries. Never accept
prebuilt client objects, arbitrary link flags or application callbacks here.
"""
import hashlib
from pathlib import Path

from proof import require

ROOT = Path(__file__).resolve().parents[2] / "native"
DIGEST = {
    "subscription.c": "2a2b972521803a0be0d6cd962cf41737f5039d33cd893cc4811ee32f642d570f",
    "websocket.c": "2639024a90c770d7d331718e0f7d2b9218cb575e6cc5507ca64e1c41b41f2d1c",
    "reactor.c": "35e1917e989468df44a51f054460984f37595c374fefb013c35b094775e62e2a",
    "linux.c": "b9f4df1abe9f36ec2afca06c1c25b6a7022c258e66b02ee8a384b1fb8014b361",
    "postgres.c": "b3f2aa433a58f1214fb2881acb94ed12a6a28121cab51b1908477be16c67fd45",
    "redis.c": "e624d8ebeae5265de3679301875fb4d3d92650ba56b6fdaf74f4ba22abd375dd",
    "sqlite.c": "b84e5ef901d45993c4e06bbab0003ed2f7c64719317e0dc18d6f2a1fa93d465a",
    "worker.c": "1ce2c336e39e46387b350c71a55604ec7e144e7860352876d1d0d57af33e17e2",
}
LINK = {"-lpq": "postgres.c", "-l:libpq.so.5": "postgres.c", "-lsqlite3": "sqlite.c",
        "-lhiredis": "redis.c", "-lpthread": "worker.c", "-l:libcrypto.so.3": "websocket.c"}
IMPORTS = {
    "subscription.c": "calloc free recv memcmp",
    "websocket.c": "calloc free SHA1 send",
    "reactor.c": "calloc free epoll_create1 eventfd epoll_ctl epoll_wait",
    "linux.c": """asprintf dirname fchmod fdatasync free fsync kill malloc mkostemp mlockall
        munlockall poll posix_spawnp recv rename sched_getaffinity sched_getcpu sched_setaffinity
        send strdup syscall unlink htons inet_pton getsockopt mkdir pipe2 getpid getppid prctl
        sigaction sigemptyset sigaddset sigdelset sigismember sigprocmask signalfd posix_spawnattr_init
        posix_spawnattr_setsigmask posix_spawnattr_setflags posix_spawnattr_destroy""",
    "worker.c": """calloc free malloc send pthread_cond_destroy pthread_cond_init pthread_cond_signal
        pthread_cond_wait pthread_create pthread_join pthread_mutex_destroy pthread_mutex_init
        pthread_mutex_lock pthread_mutex_unlock""",
    "sqlite.c": """__ctype_b_loc calloc free sqlite3_bind_parameter_count sqlite3_bind_text
        sqlite3_busy_timeout sqlite3_close sqlite3_column_bytes sqlite3_column_count
        sqlite3_column_text sqlite3_column_type sqlite3_exec sqlite3_finalize sqlite3_open_v2
        sqlite3_prepare_v2 sqlite3_step strcmp sqlite3_reset sqlite3_clear_bindings sqlite3_sql
        sqlite3_errcode sqlite3_extended_errcode sqlite3_changes sqlite3_bind_null sqlite3_bind_blob
        sqlite3_bind_int64 sqlite3_column_blob""",
    "postgres.c": """PQclear PQcmdStatus PQconnectdb PQerrorMessage PQexecParams PQfinish
        PQgetisnull PQgetlength PQgetvalue PQnfields PQntuples PQreset PQresultStatus PQstatus
        PQtransactionStatus calloc free strcmp strlen PQsetnonblocking PQsendQueryParams
        PQflush PQconsumeInput PQisBusy PQgetResult PQresultErrorField PQsocket""",
    "redis.c": """freeReplyObject redisCommandArgv redisConnectUnixWithTimeout
        redisConnectWithTimeout redisFree redisSetTimeout snprintf""",
}


def prepare(extra, libraries, work):
    """Compile the hashed bytes in the private build, retaining argument order."""
    adapters = {}
    for i, path in enumerate(extra):
        if path.parent != ROOT or path.name not in DIGEST:
            continue
        data = path.read_bytes()
        require(hashlib.sha256(data).hexdigest() == DIGEST[path.name],
                "unreviewed Linux adapter " + path.name)
        adapters[i] = path.name
        extra[i] = work / ("adapter-" + path.name)
        extra[i].write_bytes(data)
    for flag in libraries:
        require(LINK[flag] in adapters.values(), "missing reviewed Linux adapter for " + flag)
    return adapters
