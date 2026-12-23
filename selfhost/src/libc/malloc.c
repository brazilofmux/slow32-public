/* malloc.c -- heap allocator for selfhost libc
 * Ported from runtime/malloc.c for cc-min/s32-cc compilation.
 * Uses linker-provided __heap_start/__heap_end via asm helpers.
 * Single free-list with boundary tags and coalescing.
 *
 * Block layout:
 *   [size:4] [payload ...] [footer_size:4]
 * size field: total block size, LSB = allocated flag.
 * Free blocks additionally store next/prev pointers at offset 4,8.
 */

char *memset(char *dst, int c, int n);
char *memcpy(char *dst, char *src, int n);

/* Linker symbols accessed via asm helpers (cc-min can't do extern vars) */
char *__get_heap_start(void);
char *__get_heap_end(void);

#define ALIGNMENT 8
#define ALLOC_BIT 1
#define SIZE_MASK -8
#define HDR_SIZE 8
#define FTR_SIZE 4
#define MIN_BLK 24
/* All but the last page of the largest address space, 2 GB.  Turned away before any size
 * arithmetic, so align_up and the header and footer cannot carry a
 * request just under 2 GB negative, where every block looks big enough. */
#define MAX_REQ 0x7FFFF000

/* Free node: overlaid on free blocks at offset 0 */
struct fnode {
    int size;
    struct fnode *next;
    struct fnode *prev;
};

static struct fnode free_head;
static int heap_ready;

/* Cached heap bounds (set once in heap_init) */
static char *heap_lo;
static char *heap_hi;

static int align_up(int v) {
    return (v + ALIGNMENT - 1) & SIZE_MASK;
}

static int blk_size(char *blk) {
    return *((int *)blk) & SIZE_MASK;
}

static int blk_alloc(char *blk) {
    return *((int *)blk) & ALLOC_BIT;
}

static void set_footer(char *blk, int sz) {
    *((int *)(blk + sz - FTR_SIZE)) = sz;
}

static void list_add(char *blk) {
    struct fnode *node;
    struct fnode *head;
    node = (struct fnode *)blk;
    head = &free_head;
    node->next = head->next;
    node->prev = head;
    head->next->prev = node;
    head->next = node;
}

static void list_remove(char *blk) {
    struct fnode *node;
    node = (struct fnode *)blk;
    node->prev->next = node->next;
    node->next->prev = node->prev;
}

static void heap_init(void) {
    int start;
    int astart;
    char *first;
    int sz;
    if (heap_ready) return;
    free_head.next = &free_head;
    free_head.prev = &free_head;
    free_head.size = 0;
    heap_lo = __get_heap_start();
    heap_hi = __get_heap_end();
    start = (int)heap_lo;
    astart = align_up(start);
    if (astart + MIN_BLK > (int)heap_hi) return;
    first = (char *)astart;
    sz = ((int)heap_hi - astart) & SIZE_MASK;
    if (sz < MIN_BLK) return;
    *((int *)first) = sz;
    set_footer(first, sz);
    list_add(first);
    heap_ready = 1;
}

char *malloc(int size) {
    int need;
    struct fnode *cur;
    struct fnode *sent;
    char *blk;
    int bsz;
    int rem;
    char *nb;
    if (size <= 0 || size > MAX_REQ) return (char *)0;
    if (!heap_ready) heap_init();
    need = align_up(HDR_SIZE + align_up(size) + FTR_SIZE);
    if (need < MIN_BLK) need = MIN_BLK;
    sent = &free_head;
    cur = sent->next;
    while (cur != sent) {
        blk = (char *)cur;
        bsz = blk_size(blk);
        if (bsz >= need) {
            if (bsz >= need + MIN_BLK) {
                rem = bsz - need;
                list_remove(blk);
                *((int *)blk) = need | ALLOC_BIT;
                set_footer(blk, need);
                nb = blk + need;
                *((int *)nb) = rem;
                set_footer(nb, rem);
                list_add(nb);
            } else {
                list_remove(blk);
                *((int *)blk) = *((int *)blk) | ALLOC_BIT;
            }
            return blk + HDR_SIZE;
        }
        cur = cur->next;
    }
    return (char *)0;
}

void free(char *ptr) {
    char *blk;
    int sz;
    char *nblk;
    int *pftr;
    int psz;
    char *pblk;
    if (!ptr) return;
    blk = ptr - HDR_SIZE;
    sz = blk_size(blk);
    *((int *)blk) = *((int *)blk) & ~ALLOC_BIT;
    /* coalesce next */
    nblk = blk + sz;
    if (nblk < heap_hi) {
        if (!blk_alloc(nblk)) {
            list_remove(nblk);
            sz = sz + blk_size(nblk);
            *((int *)blk) = sz;
            set_footer(blk, sz);
        }
    }
    /* coalesce prev */
    if (blk > heap_lo) {
        pftr = (int *)(blk - FTR_SIZE);
        if ((int)pftr >= (int)heap_lo) {
            psz = *pftr & SIZE_MASK;
            if (psz > 0) {
                pblk = blk - psz;
                if (!blk_alloc(pblk)) {
                    list_remove(pblk);
                    sz = blk_size(pblk) + sz;
                    *((int *)pblk) = sz;
                    set_footer(pblk, sz);
                    blk = pblk;
                }
            }
        }
    }
    list_add(blk);
}

/* Memory aligned to a power of two (7.22.3.1).  Up to ALIGNMENT, malloc's
 * own.  Past it, a block with room to spare is taken and split in two:
 * the lead (at least a minimum block, so it can stand alone) is freed,
 * and the rest, whose payload starts on the boundary, is the caller's --
 * an ordinary block with header and footer, so free takes it as any. */
char *aligned_alloc(unsigned int alignment, unsigned int size) {
    char *raw;
    char *blk;
    char *nblk;
    int total;
    int al;
    int want;
    int lead;
    if (alignment == 0 || (alignment & (alignment - 1)) != 0) return (char *)0;
    if (alignment <= ALIGNMENT) return malloc((int)size);
    if (size > MAX_REQ || alignment > MAX_REQ || size + alignment > MAX_REQ - MIN_BLK) return (char *)0;
    al = (int)alignment;
    raw = malloc((int)size + al + MIN_BLK);
    if (!raw) return (char *)0;
    blk = raw - HDR_SIZE;
    total = blk_size(blk);
    want = ((int)raw + MIN_BLK + al - 1) & (0 - al);
    lead = want - (int)raw;
    nblk = blk + lead;
    *((int *)nblk) = (total - lead) | ALLOC_BIT;
    set_footer(nblk, total - lead);
    *((int *)blk) = lead | ALLOC_BIT;
    set_footer(blk, lead);
    free(blk + HDR_SIZE);
    return nblk + HDR_SIZE;
}

/* nmemb * size, refused when the product does not fit (7.22.3.2) -- in
 * unsigned arithmetic: with int, calloc(SIZE_MAX, SIZE_MAX) was
 * (-1)*(-1) = 1, which passed the test and gave one byte.  More than an
 * int's worth is more than malloc here takes. */
char *calloc(unsigned int nmemb, unsigned int size) {
    unsigned int total;
    char *ptr;
    if (size != 0 && nmemb > 0xFFFFFFFFu / size) return (char *)0;
    total = nmemb * size;
    if (total > 0x7FFFFFFFu) return (char *)0;
    ptr = malloc((int)total);
    if (ptr) memset(ptr, 0, total);
    return ptr;
}

char *realloc(char *ptr, int size) {
    char *blk;
    int cur_sz;
    int payload;
    int need;
    char *nblk;
    int nsz;
    int ntot;
    int rem;
    char *sb;
    char *np;
    int cp;
    if (!ptr) return malloc(size);
    if (size == 0) { free(ptr); return (char *)0; }
    /* a size_t past 2 GB arrives negative: refuse it, keeping the block */
    if (size < 0 || size > MAX_REQ) return (char *)0;
    blk = ptr - HDR_SIZE;
    cur_sz = blk_size(blk);
    payload = cur_sz - HDR_SIZE - FTR_SIZE;
    if (payload >= size) return ptr;
    need = align_up(HDR_SIZE + align_up(size) + FTR_SIZE);
    nblk = blk + cur_sz;
    if (nblk < heap_hi && !blk_alloc(nblk)) {
        nsz = blk_size(nblk);
        if (cur_sz + nsz >= need) {
            list_remove(nblk);
            ntot = cur_sz + nsz;
            *((int *)blk) = ntot | ALLOC_BIT;
            set_footer(blk, ntot);
            if (ntot >= need + MIN_BLK) {
                rem = ntot - need;
                *((int *)blk) = need | ALLOC_BIT;
                set_footer(blk, need);
                sb = blk + need;
                *((int *)sb) = rem;
                set_footer(sb, rem);
                list_add(sb);
            }
            return ptr;
        }
    }
    np = malloc(size);
    if (np) {
        cp = payload;
        if (size < cp) cp = size;
        memcpy(np, ptr, cp);
        free(ptr);
    }
    return np;
}
