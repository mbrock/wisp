// Matched-size objects isolate segregation from headers, dispatch and row size.
// Both tags use the same 2-word shape. Indices address physical slots.
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <time.h>

#ifndef WIDTH
#define WIDTH 32
#endif
#if WIDTH == 32
typedef uint32_t word;
#else
typedef uint64_t word;
#endif
typedef struct { word value, next; } pair;
enum { N = 1 << 20, END = 0x88000000u, MASK = (1 << 26) - 1 };

static uint64_t now(void) {
    struct timespec t;
    clock_gettime(CLOCK_MONOTONIC, &t);
    return t.tv_sec * 1000000000ull + t.tv_nsec;
}

static unsigned slot(unsigned i, unsigned tag, int mixed) {
    return mixed ? 2 * i + tag : i + N * tag;
}

__attribute__((noinline, noclone))
static uint64_t sum(const pair *heap, word p) {
    uint64_t total = 0;
    while (p != END) {
#ifdef DIRECT
        (void)heap;
        const pair *x = (const pair *)(uintptr_t)p;
#else
        const pair *x = &heap[(p >> 1) & MASK];
#endif
        total += x->value;
        p = x->next;
    }
    return total;
}

int main(int argc, char **argv) {
    if (argc != 5) return 2;
    unsigned seed = atoi(argv[1]);
    int mixed = atoi(argv[2]), both = atoi(argv[3]), shuffle = atoi(argv[4]);
    pair *heap = aligned_alloc(64, 2 * N * sizeof(pair));
    unsigned *order = malloc(N * sizeof(unsigned));
    if (!heap || !order) return 3;
    for (unsigned i = 0; i < N; i++) order[i] = i;
    if (shuffle) {
        for (unsigned i = N - 1; i > 0; i--) {
            unsigned j = rand_r(&seed) % (i + 1);
            unsigned t = order[i]; order[i] = order[j]; order[j] = t;
        }
    }
    word head = END;
    for (unsigned k = 0; k < N; k++) {
        for (int tag = 1; tag >= 0; tag--) {
            unsigned pos = slot(order[k], tag, mixed);
            heap[pos] = (pair){ k, head };
            if (both || tag == 0) {
#ifdef DIRECT
                head = (uintptr_t)&heap[pos];
#else
                head = ((21u + tag) << 27) | (pos << 1);
#endif
            }
        }
    }
    uint64_t expected = (uint64_t)N * (N - 1) / 2 * (1 + both);
    if (sum(heap, head) != expected) return 4;
    uint64_t ns = 0;
    for (int r = 0; r < 3; r++) {
        __asm__ volatile("" ::: "memory");
        uint64_t start = now();
        uint64_t actual = sum(heap, head);
        ns += now() - start;
        if (actual != expected) return 5;
    }
    printf("%llu\n", (unsigned long long)ns);
    free(heap); free(order);
}
