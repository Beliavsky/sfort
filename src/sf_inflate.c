/* SPDX-License-Identifier: MIT
 * gzip decompression (RFC 1952 around RFC 1951 deflate), for reading the
 * module files gfortran writes (see sf_modfile.f90). A small inflate:
 * stored, fixed-Huffman and dynamic-Huffman blocks. */
#include <stddef.h>

typedef struct {
    const unsigned char *in;
    size_t inlen, pos;
    unsigned bitbuf, bitcnt;
    unsigned char *out;
    size_t outcap, outlen;
    int err;
} state_t;

typedef struct {
    unsigned short count[16];  /* codes of each length */
    unsigned short symbol[320]; /* symbols, ordered by code */
} huff_t;

static unsigned bits(state_t *s, unsigned need) {
    unsigned v;
    while (s->bitcnt < need) {
        if (s->pos >= s->inlen) { s->err = 1; return 0; }
        s->bitbuf |= (unsigned)s->in[s->pos++] << s->bitcnt;
        s->bitcnt += 8;
    }
    v = s->bitbuf & ((1u << need) - 1u);
    s->bitbuf >>= need;
    s->bitcnt -= need;
    return v;
}

static void put(state_t *s, unsigned char c) {
    if (s->outlen >= s->outcap) { s->err = 2; return; }
    s->out[s->outlen++] = c;
}

/* Build a canonical Huffman decoder from code lengths; 0 if complete or
 * incomplete-but-usable, -1 if over-subscribed. */
static int build(huff_t *h, const unsigned short *len, int n) {
    unsigned short offs[16];
    int i, left;
    for (i = 0; i < 16; i++) h->count[i] = 0;
    for (i = 0; i < n; i++) h->count[len[i]]++;
    if (h->count[0] == n) return 0;
    left = 1;
    for (i = 1; i < 16; i++) {
        left <<= 1;
        left -= h->count[i];
        if (left < 0) return -1;
    }
    offs[1] = 0;
    for (i = 1; i < 15; i++) offs[i + 1] = offs[i] + h->count[i];
    for (i = 0; i < n; i++)
        if (len[i] != 0) h->symbol[offs[len[i]]++] = (unsigned short)i;
    return 0;
}

static int decode(state_t *s, const huff_t *h) {
    int code = 0, first = 0, index = 0, len, count;
    for (len = 1; len < 16; len++) {
        code |= (int)bits(s, 1);
        if (s->err) return -1;
        count = h->count[len];
        if (code - count < first) return h->symbol[index + (code - first)];
        index += count;
        first += count;
        first <<= 1;
        code <<= 1;
    }
    s->err = 3;
    return -1;
}

static const unsigned short lbase[29] = {3, 4, 5, 6, 7, 8, 9, 10, 11, 13, 15, 17, 19, 23, 27, 31,
                                         35, 43, 51, 59, 67, 83, 99, 115, 131, 163, 195, 227, 258};
static const unsigned short lext[29] = {0, 0, 0, 0, 0, 0, 0, 0, 1, 1, 1, 1, 2, 2, 2, 2,
                                        3, 3, 3, 3, 4, 4, 4, 4, 5, 5, 5, 5, 0};
static const unsigned short dbase[30] = {1, 2, 3, 4, 5, 7, 9, 13, 17, 25, 33, 49, 65, 97, 129, 193,
                                         257, 385, 513, 769, 1025, 1537, 2049, 3073, 4097, 6145,
                                         8193, 12289, 16385, 24577};
static const unsigned short dext[30] = {0, 0, 0, 0, 1, 1, 2, 2, 3, 3, 4, 4, 5, 5, 6, 6,
                                        7, 7, 8, 8, 9, 9, 10, 10, 11, 11, 12, 12, 13, 13};

static void codes(state_t *s, const huff_t *lh, const huff_t *dh) {
    int sym, len, d;
    size_t dist;
    for (;;) {
        sym = decode(s, lh);
        if (s->err) return;
        if (sym < 256) {
            put(s, (unsigned char)sym);
            if (s->err) return;
        } else if (sym == 256) {
            return;
        } else {
            sym -= 257;
            if (sym >= 29) { s->err = 4; return; }
            len = lbase[sym] + (int)bits(s, lext[sym]);
            d = decode(s, dh);
            if (s->err || d < 0 || d >= 30) { s->err = 4; return; }
            dist = dbase[d] + bits(s, dext[d]);
            if (dist > s->outlen) { s->err = 5; return; }
            while (len--) {
                put(s, s->out[s->outlen - dist]);
                if (s->err) return;
            }
        }
    }
}

static void fixed(state_t *s) {
    static huff_t lh, dh;
    static int built = 0;
    unsigned short len[288];
    int i;
    if (!built) {
        for (i = 0; i < 144; i++) len[i] = 8;
        for (; i < 256; i++) len[i] = 9;
        for (; i < 280; i++) len[i] = 7;
        for (; i < 288; i++) len[i] = 8;
        build(&lh, len, 288);
        for (i = 0; i < 30; i++) len[i] = 5;
        build(&dh, len, 30);
        built = 1;
    }
    codes(s, &lh, &dh);
}

static void dynamic(state_t *s) {
    static const unsigned char order[19] = {16, 17, 18, 0, 8, 7, 9, 6, 10, 5, 11, 4, 12, 3, 13, 2, 14, 1, 15};
    unsigned short len[320];
    huff_t lh, dh;
    int nlen, ndist, ncode, i, sym, rep;
    nlen = (int)bits(s, 5) + 257;
    ndist = (int)bits(s, 5) + 1;
    ncode = (int)bits(s, 4) + 4;
    if (s->err || nlen > 286 || ndist > 30) { s->err = 6; return; }
    for (i = 0; i < 19; i++) len[i] = 0;
    for (i = 0; i < ncode; i++) len[order[i]] = (unsigned short)bits(s, 3);
    if (build(&lh, len, 19) != 0) { s->err = 6; return; }
    i = 0;
    while (i < nlen + ndist) {
        sym = decode(s, &lh);
        if (s->err) return;
        if (sym < 16) {
            len[i++] = (unsigned short)sym;
        } else {
            unsigned short prev = 0;
            if (sym == 16) {
                if (i == 0) { s->err = 6; return; }
                prev = len[i - 1];
                rep = 3 + (int)bits(s, 2);
            } else if (sym == 17) {
                rep = 3 + (int)bits(s, 3);
            } else {
                rep = 11 + (int)bits(s, 7);
            }
            if (i + rep > nlen + ndist) { s->err = 6; return; }
            while (rep--) len[i++] = prev;
        }
    }
    if (build(&lh, len, nlen) < 0 || build(&dh, len + nlen, ndist) < 0) { s->err = 6; return; }
    codes(s, &lh, &dh);
}

/* The decompressed length of gzip data in[0:inlen] (from its trailer), so
 * that the caller can size the output; -1 if it is not gzip data. */
long sf_gunzip_size(const unsigned char *in, long inlen) {
    if (inlen < 18 || in[0] != 0x1f || in[1] != 0x8b) return -1;
    return (long)in[inlen - 4] | ((long)in[inlen - 3] << 8) | ((long)in[inlen - 2] << 16) |
           ((long)in[inlen - 1] << 24);
}

/* Decompress gzip data into out[0:outcap]: the length written, or -1. */
long sf_gunzip(const unsigned char *in, long inlen, unsigned char *out, long outcap) {
    state_t s;
    size_t p;
    int flags, last, type;
    if (inlen < 18 || in[0] != 0x1f || in[1] != 0x8b || in[2] != 8) return -1;
    flags = in[3];
    p = 10;
    if (flags & 4) p += 2 + (size_t)(in[p] | (in[p + 1] << 8));   /* FEXTRA */
    if (flags & 8) { while (p < (size_t)inlen && in[p]) p++; p++; } /* FNAME */
    if (flags & 16) { while (p < (size_t)inlen && in[p]) p++; p++; } /* FCOMMENT */
    if (flags & 2) p += 2;                                         /* FHCRC */
    s.in = in;
    s.inlen = (size_t)inlen;
    s.pos = p;
    s.bitbuf = 0;
    s.bitcnt = 0;
    s.out = out;
    s.outcap = (size_t)outcap;
    s.outlen = 0;
    s.err = 0;
    do {
        last = (int)bits(&s, 1);
        type = (int)bits(&s, 2);
        if (s.err) return -1;
        if (type == 0) {
            unsigned n;
            s.bitbuf = 0;
            s.bitcnt = 0;
            if (s.pos + 4 > s.inlen) return -1;
            n = s.in[s.pos] | (s.in[s.pos + 1] << 8);
            s.pos += 4;
            if (s.pos + n > s.inlen) return -1;
            while (n--) {
                put(&s, s.in[s.pos++]);
                if (s.err) return -1;
            }
        } else if (type == 1) {
            fixed(&s);
        } else if (type == 2) {
            dynamic(&s);
        } else {
            return -1;
        }
        if (s.err) return -1;
    } while (!last);
    return (long)s.outlen;
}
