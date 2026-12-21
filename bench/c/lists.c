#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>

typedef struct Node {
    int64_t val;
    struct Node *next;
} Node;

#define ARENA_NODES (1024 * 1024)
static Node arena[ARENA_NODES];
static size_t arena_top = 0;

static inline Node *alloc_node(int64_t v, Node *next) {
    Node *p = &arena[arena_top++];
    p->val = v;
    p->next = next;
    return p;
}

static Node *rev_list(Node *xs) {
    Node *acc = NULL;
    while (xs) {
        acc = alloc_node(xs->val, acc);
        xs = xs->next;
    }
    return acc;
}

static int64_t one_round(int64_t n) {
    arena_top = 0;
    Node *xs = NULL;
    for (int64_t i = n; i >= 1; i--) xs = alloc_node(i, xs);
    Node *ys_rev = NULL;
    for (Node *p = xs; p; p = p->next) ys_rev = alloc_node(p->val * 3, ys_rev);
    Node *ys = rev_list(ys_rev);
    Node *zs_rev = NULL;
    for (Node *p = ys; p; p = p->next) {
        if ((p->val % 2) == 0) zs_rev = alloc_node(p->val, zs_rev);
    }
    Node *zs = rev_list(zs_rev);
    Node *rs = rev_list(zs);
    int64_t sum = 0;
    for (Node *p = rs; p; p = p->next) sum += p->val;
    return sum;
}

int main(void) {
    long long n = 0;
    if (scanf("%lld", &n) != 1) return 1;
    int64_t total = 0;
    for (int k = 0; k < 40; k++) {
        total += one_round((int64_t)n);
    }
    printf("%lld\n", (long long)total);
    return 0;
}
