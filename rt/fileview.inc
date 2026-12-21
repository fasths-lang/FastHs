/* Opt-in regular file IO for System.FileView. Small files use a region
   copy. Larger POSIX files borrow pages from the page cache. The caller
   guarantees file stability until all scoped workers have joined. */
#ifndef _WIN32
#include <sys/stat.h>
#include <sys/mman.h>

typedef struct FileView {
    struct FileView *previous;
    int64_t depth;
    void *address;
    size_t bytes;
    int fd;
} FileView;

static FileView *active_views;

static void release_file_views(void) {
    while (active_views && active_views->depth == fast_rt_region_depth) {
        FileView *view = active_views;
        active_views = view->previous;
        os_close(view->fd);
        if (munmap(view->address, view->bytes) != 0)
            fast_rt_panic("file view release failed");
    }
}
#endif

void fast_rt_file_view(FastStr *out, const char *p, int64_t len) {
    if (fast_rt_region_depth <= 0) fast_rt_panic("file view outside of any region");
    size_t available = reg_stack[fast_rt_region_depth - 1].limit -
                       (size_t)(fast_rt_cur_ptr - fast_pool);
    out->ptr = "";
    out->len = -1;
#ifdef _WIN32
    int fd = os_open_in(copy_path(p, len));
    if (fd < 0) return;
    int64_t size = os_seek(fd, 0, SEEK_END);
    if (size < 0 || os_seek(fd, 0, SEEK_SET) < 0) goto done;
#else
    int fd = open(copy_path(p, len), O_RDONLY | O_NONBLOCK | O_CLOEXEC);
    if (fd < 0) return;
    struct stat st;
    if (fstat(fd, &st) || !S_ISREG(st.st_mode) || st.st_size < 0) goto done;
    int64_t size = st.st_size;
    if (size >= 512 * 1024) {
        if (available < sizeof(FileView)) goto done;
        void *base = mmap(NULL, (size_t)size, PROT_READ, MAP_PRIVATE, fd, 0);
        if (base == MAP_FAILED) goto done;
        FileView *view = fast_rt_alloc(sizeof(FileView));
        view->previous = active_views;
        view->depth = fast_rt_region_depth;
        view->address = base;
        view->bytes = (size_t)size;
        view->fd = fd;
        active_views = view;
        out->ptr = base;
        out->len = size;
        return;  /* The region now owns both the mapping and the descriptor. */
    }
#endif
    if (size == 0) {
        out->len = 0;
        goto done;
    }
    if ((uint64_t)size > available) goto done;
    char *buf = fast_rt_alloc(size);
    int64_t got = 0;
    while (got < size) {
        int64_t n = os_read(fd, buf + got, (size_t)(size - got));
        if (n < 0 && errno == EINTR) continue;
        if (n <= 0) goto done;
        got += n;
    }
    out->ptr = buf;
    out->len = size;
done:
    os_close(fd);
}

/* The owner holds the view list constant until the parallel join. A
   positioned read copies the requested slice into private scratch without
   populating the page tables for the original whole-file mapping. Ordinary
   strings, oversize windows and failed reads use the original view. */
const char *fast_rt_window_data(const char *p, int64_t len, char *scratch, int64_t cap) {
#ifndef _WIN32
    if (len <= 0 || len > cap) return p;
    for (const FileView *v = active_views; v; v = v->previous) {
        uintptr_t off = (uintptr_t)p - (uintptr_t)v->address;
        if (off > v->bytes || (uint64_t)len > v->bytes - off) continue;
        int64_t got = 0;
        while (got < len) {
            ssize_t n = pread(v->fd, scratch + got, (size_t)(len - got), (off_t)off + got);
            if (n < 0 && errno == EINTR) continue;
            if (n <= 0) return p;
            got += n;
        }
        return scratch;
    }
#else
    (void)len; (void)scratch; (void)cap;
#endif
    return p;
}

void fast_rt_file_window(FastStr *out, const char *p, int64_t len) {
    out->ptr = p;
    out->len = len;
#ifndef _WIN32
    if (active_views && len > 0)
        out->ptr = fast_rt_window_data(p, len, fast_rt_alloc(len), len);
#endif
}
