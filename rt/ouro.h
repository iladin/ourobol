/* ouro.h - the ourobol runtime.
 *
 * Every program that ourobol compiles includes this header and nothing else.
 * Working storage is one byte array, `ws`, laid out exactly as the COBOL
 * DATA DIVISION says. Numeric DISPLAY items are ASCII digits with the sign
 * overpunched on the last byte the GnuCOBOL way: 0x70 + digit when negative
 * ('p'..'y').
 *
 * Integer arithmetic is in 128-bit integers and checks every step for
 * overflow, so an intermediate result past 38 digits stops the run instead of
 * wrapping. Arithmetic with decimal places runs on 38-digit scaled integers
 * (see "decimal arithmetic" below).
 */
#ifndef OURO_H
#define OURO_H

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

/* integers, and the intermediate results of integer arithmetic: 128 bits,
   so that BINARY-DOUBLE and 18-digit items can be multiplied */
typedef __int128 rtn;
typedef unsigned __int128 rtu;

#define RT_MAXSTK 4096
struct rt_frame { void *ret; int end; };
static struct rt_frame rt_stk[RT_MAXSTK];
static int rt_sp;
static rtn rt_rc;           /* RETURN-CODE */
static rtn rt_tm[16384];    /* PERFORM n TIMES counters, one per site */
static int rt_st;           /* status of the last file operation */
static const char *rt_where = "";

static void rt_fatal(const char *msg)
{
    fflush(stdout);
    fprintf(stderr, "ourobol runtime: %s%s%s\n", msg,
            *rt_where ? " in " : "", rt_where);
    exit(70);
}

static void rt_push(void *ret, int end)
{
    if (rt_sp >= RT_MAXSTK)
        rt_fatal("PERFORM nested too deeply (a paragraph PERFORMs itself?)");
    rt_stk[rt_sp].ret = ret;
    rt_stk[rt_sp].end = end;
    rt_sp++;
}

/* ---- numeric items ----
   The third argument of rt_gz, rt_sz and the functions like them is the
   item's format. A DISPLAY item's is its sign flag, 0 or 1. Any other
   item's is RT_P (PACKED-DECIMAL), RT_B (BINARY, COMP, COMP-4: big-endian
   and cut to its digits) or RT_N (COMP-5, BINARY-CHAR and the like:
   native byte order, cut only by its size) of its digits and sign flag.
   RT_MV marks a MOVE, which stores the absolute value in an unsigned
   RT_N item where arithmetic wraps around. */
#define RT_P(d, s) (2 | (s) | ((d) << 4))
#define RT_B(d, s) (4 | (s) | ((d) << 4))
#define RT_N(d, s) (6 | (s) | ((d) << 4))
#define RT_MV 8
#define RT_USE(f) (((f) >> 1) & 3)
#define RT_DIG(f) ((f) >> 4)

static unsigned long long rt_p10u(int d)
{
    unsigned long long m = 1;
    while (d-- > 0)
        m *= 10;
    return m;
}

/* the raw bits of an n-byte binary item, big-endian or native */
static unsigned long long rt_gbits(const unsigned char *p, int n, int big)
{
    unsigned long long u = 0;
    int i;
    for (i = 0; i < n; i++)
        u = u << 8 | p[big ? i : n - 1 - i];
    return u;
}

static rtn rt_gzx(const unsigned char *p, int n, int f)
{
    if (RT_USE(f) == 1) {
        rtn v = 0;
        int i, sign = 0;
        for (i = 0; i < n; i++) {
            v = v * 10 + (p[i] >> 4);
            if (i < n - 1)
                v = v * 10 + (p[i] & 15);
            else
                sign = p[i] & 15;
        }
        return sign == 0xD || sign == 0xB ? -v : v;
    } else {
        unsigned long long u = rt_gbits(p, n, RT_USE(f) == 2);
        if (!(f & 1))
            return (rtn)u;
        if (n < 8 && (u >> (8 * n - 1)) & 1)
            u |= ~0ULL << (8 * n);
        return (rtn)(long long)u;
    }
}

static void rt_szx(unsigned char *p, int n, int f, rtn v)
{
    int neg = v < 0, i;
    rtu w = neg ? (rtu)0 - (rtu)v : (rtu)v;
    unsigned long long u;
    switch (RT_USE(f)) {
    case 1:
        u = (unsigned long long)(w % rt_p10u(RT_DIG(f)));
        p[n - 1] = (unsigned char)((u % 10) << 4
                   | (!(f & 1) ? 0xF : neg && u ? 0xD : 0xC));
        u /= 10;
        for (i = n - 2; i >= 0; i--) {
            p[i] = (unsigned char)(u % 10);
            u /= 10;
            p[i] |= (unsigned char)(u % 10 << 4);
            u /= 10;
        }
        return;
    case 2:
        u = (unsigned long long)(w % rt_p10u(RT_DIG(f)));
        if (neg && (f & 1))
            u = 0ULL - u;
        for (i = n - 1; i >= 0; i--) {
            p[i] = (unsigned char)u;
            u >>= 8;
        }
        return;
    default:
        if (!neg || ((f & RT_MV) && !(f & 1)))
            u = (unsigned long long)w;
        else
            u = (unsigned long long)v;
        for (i = 0; i < n; i++) {
            p[i] = (unsigned char)u;
            u >>= 8;
        }
    }
}

static rtn rt_gz(const unsigned char *p, int n, int sgn)
{
    if (sgn > 1)
        return rt_gzx(p, n, sgn);
    rtn v = 0;
    int i, neg = 0;
    for (i = 0; i < n - 1; i++)
        v = v * 10 + (p[i] & 15);
    if (n > 0) {
        unsigned char c = p[n - 1];
        if (sgn && (c & 0xF0) == 0x70)
            neg = 1;
        v = v * 10 + (c & 15);
    }
    return neg ? -v : v;
}

static void rt_sz(unsigned char *p, int n, int sgn, rtn v)
{
    rtu u;
    int i, neg = v < 0;
    if (sgn > 1) {
        rt_szx(p, n, sgn, v);
        return;
    }
    u = neg ? (rtu)0 - (rtu)v : (rtu)v;
    for (i = n - 1; i >= 0; i--) {
        p[i] = (unsigned char)('0' + (int)(u % 10));
        u /= 10;
    }
    if (sgn && neg && n > 0)
        p[n - 1] = (unsigned char)(0x70 | (p[n - 1] & 15));
}

static rtn rt_add(rtn a, rtn b)
{
    rtn r;
    if (__builtin_add_overflow(a, b, &r))
        rt_fatal("intermediate result exceeds 128 bits");
    return r;
}

static rtn rt_sub(rtn a, rtn b)
{
    rtn r;
    if (__builtin_sub_overflow(a, b, &r))
        rt_fatal("intermediate result exceeds 128 bits");
    return r;
}

static rtn rt_mul(rtn a, rtn b)
{
    rtn r;
    if (__builtin_mul_overflow(a, b, &r))
        rt_fatal("intermediate result exceeds 128 bits");
    return r;
}

static rtn rt_div(rtn a, rtn b)
{
    if (b == 0)
        rt_fatal("division by zero");
    if (b == -1)
        return rt_sub(0, a);
    return a / b;               /* truncates toward zero, as COBOL stores */
}

static rtn rt_pow(rtn a, rtn b)
{
    rtn r = 1;
    if (b < 0)
        rt_fatal("negative exponent (ROADMAP: decimal arithmetic)");
    while (b-- > 0)
        r = rt_mul(r, a);
    return r;
}

static rtn rt_neg(rtn a)
{
    return rt_sub(0, a);
}

/* ---- decimal arithmetic ----
 *
 * A decimal value is an integer v and a scale s >= 0, worth v / 10^s, with
 * |v| < 10^38. Arithmetic that touches an item or literal with decimal
 * places, a quotient that feeds more arithmetic, or an exponent runs on
 * these. When a result needs more than 38 digits, fractional digits are cut
 * (toward zero) to make room; an integer part past 38 digits stops the run.
 * A quotient keeps about 20 significant digits. GnuCOBOL keeps more, so the
 * two can differ in the last places of a long chain of divisions.
 */

typedef __int128 rtw;
typedef struct { rtw v; int s; } rtd;
#define RT_DMAX 38

static rtw rt_p10t[RT_DMAX + 1];

static rtw rt_p10(int k)
{
    if (!rt_p10t[0]) {
        int i;
        rt_p10t[0] = 1;
        for (i = 1; i <= RT_DMAX; i++)
            rt_p10t[i] = rt_p10t[i - 1] * 10;
    }
    return rt_p10t[k];
}

/* how many digits |v| has; 0 has none */
static int rt_ddigs(rtw v)
{
    int n = 0;
    if (v < 0)
        v = -v;
    while (n <= RT_DMAX && v >= rt_p10(n))
        n++;
    return n;
}

static rtd rt_dk(rtn v, int s)
{
    rtd r;
    r.v = v;
    r.s = s;
    return r;
}

/* drop k fractional digits, toward zero */
static void rt_dcut(rtd *a, int k)
{
    a->v = k > RT_DMAX ? 0 : a->v / rt_p10(k);
    a->s -= k;
}

/* bring a back under 38 digits and 38 decimal places, and s up to 0 */
static rtd rt_dfit(rtd a)
{
    while (a.s < 0) {
        if (rt_ddigs(a.v) >= RT_DMAX)
            rt_fatal("intermediate result exceeds 38 digits");
        a.v *= 10;
        a.s++;
    }
    if (a.s > RT_DMAX)
        rt_dcut(&a, a.s - RT_DMAX);
    while (rt_ddigs(a.v) > RT_DMAX) {
        if (a.s <= 0)
            rt_fatal("intermediate result exceeds 38 digits");
        rt_dcut(&a, 1);
    }
    return a;
}

/* give a and b the same scale: raise the smaller one as far as it goes,
   then cut the other down to it */
static void rt_dalign(rtd *a, rtd *b)
{
    rtd *lo, *hi;
    int k, room;
    if (a->s == b->s)
        return;
    lo = a->s < b->s ? a : b;
    hi = lo == a ? b : a;
    k = hi->s - lo->s;
    room = lo->v ? RT_DMAX - rt_ddigs(lo->v) : k;
    if (room > k)
        room = k;
    if (room < 0)
        room = 0;
    lo->v *= rt_p10(room);
    lo->s += room;
    if (hi->s > lo->s)
        rt_dcut(hi, hi->s - lo->s);
}

static rtd rt_dadd(rtd a, rtd b)
{
    rtd r;
    rt_dalign(&a, &b);
    while (__builtin_add_overflow(a.v, b.v, &r.v)) {
        if (a.s <= 0)
            rt_fatal("intermediate result exceeds 38 digits");
        rt_dcut(&a, 1);
        rt_dcut(&b, 1);
    }
    r.s = a.s;
    return rt_dfit(r);
}

static rtd rt_dneg(rtd a)
{
    a.v = -a.v;
    return a;
}

static rtd rt_dsub(rtd a, rtd b)
{
    return rt_dadd(a, rt_dneg(b));
}

static rtd rt_dmul(rtd a, rtd b)
{
    rtd r;
    while (rt_ddigs(a.v) + rt_ddigs(b.v) > RT_DMAX) {
        rtd *c = a.s > b.s || (a.s == b.s && rt_ddigs(a.v) >= rt_ddigs(b.v))
                 ? &a : &b;
        if (c->s <= 0)
            rt_fatal("intermediate result exceeds 38 digits");
        rt_dcut(c, 1);
    }
    r.v = a.v * b.v;
    r.s = a.s + b.s;
    return rt_dfit(r);
}

static rtd rt_ddiv(rtd a, rtd b)
{
    rtd r;
    int k;
    if (b.v == 0)
        rt_fatal("division by zero");
    if (a.v == 0)
        return rt_dk(0, 0);
    k = rt_ddigs(b.v) - 19;     /* a long divisor leaves the quotient few */
    if (k > b.s)                /* digits: shorten it to 19 */
        k = b.s;
    if (k > 0)
        rt_dcut(&b, k);
    if (b.v == 0)
        rt_fatal("division by zero");
    k = RT_DMAX - rt_ddigs(a.v);
    r.v = a.v * rt_p10(k) / b.v;
    r.s = a.s + k - b.s;
    return rt_dfit(r);
}

/* a quotient of two integers, kept as a decimal */
static rtd rt_dq(rtn a, rtn b)
{
    return rt_ddiv(rt_dk(a, 0), rt_dk(b, 0));
}

static rtd rt_dpow(rtd a, rtd b)
{
    rtd r = rt_dk(1, 0);
    rtw e = b.v;
    int neg;
    if (b.s > 0) {
        if (e % rt_p10(b.s) != 0)
            rt_fatal("exponent with decimal places (ROADMAP)");
        e /= rt_p10(b.s);
    }
    neg = e < 0;
    if (neg)
        e = -e;
    if (e > 9999)
        rt_fatal("exponent too large");
    while (e-- > 0)
        r = rt_dmul(r, a);
    return neg ? rt_ddiv(rt_dk(1, 0), r) : r;
}

static int rt_dcmp(rtd a, rtd b)
{
    rt_dalign(&a, &b);
    return a.v < b.v ? -1 : a.v > b.v ? 1 : 0;
}

/* the integer part, for RETURN-CODE and the like */
static rtn rt_dint(rtd a)
{
    return a.s > RT_DMAX ? 0 : a.v / rt_p10(a.s);
}

/* store x into a numeric DISPLAY item of n digits, s of them decimal
   places: cut (or ROUNDED, round half away from zero) to s places, then
   keep the low n digits, as COBOL does without ON SIZE ERROR */
static void rt_dsz(unsigned char *p, int n, int sgn, int s, int rnd, rtd x)
{
    const rtw m = (rtw)1000000000000000000LL;
    rtw v = x.v;
    int d = s - x.s;
    if (d < 0) {
        int k = -d;
        if (rnd) {
            rtw q = k - 1 > RT_DMAX ? 0 : v / rt_p10(k - 1);
            int last = (int)(q % 10);
            q /= 10;
            if (last >= 5 || last <= -5)
                q += v < 0 ? -1 : 1;
            v = q;
        } else
            v = k > RT_DMAX ? 0 : v / rt_p10(k);
        d = 0;
    }
    if (sgn > 1 && RT_USE(sgn) == 3) {
        while (d-- > 0)
            v *= 10;
        rt_sz(p, n, sgn, (rtn)(long long)(unsigned long long)v);
        return;
    }
    v %= m;
    while (d-- > 0)
        v = v * 10 % m;
    rt_sz(p, n, sgn, (rtn)v);
}

/* DIVIDE ... REMAINDER: dividend - (quotient cut to qs places) * divisor */
static rtd rt_drem(rtd a, rtd b, int qs)
{
    rtd q = rt_ddiv(a, b);
    if (q.s > qs)
        rt_dcut(&q, q.s - qs);
    return rt_dsub(a, rt_dmul(q, b));
}

/* ---- subscripts and reference modification ---- */

static rtn rt_ix(rtn v, rtn max)
{
    if (v < 1 || v > max)
        rt_fatal("subscript out of range");
    return v - 1;
}

static rtn rt_rs(rtn start, rtn len)
{
    if (start < 1 || start > len)
        rt_fatal("reference modification start out of range");
    return start - 1;
}

static int rt_rl(rtn start, rtn n, rtn len)
{
    if (n < 1 || start + n - 1 > len)
        rt_fatal("reference modification length out of range");
    return (int)n;
}

/* ---- MOVE ---- */

static void rt_mva(unsigned char *d, int dl, const unsigned char *s, int sl)
{
    if (sl >= dl)
        memmove(d, s, (size_t)dl);
    else {
        memmove(d, s, (size_t)sl);
        memset(d + sl, ' ', (size_t)(dl - sl));
    }
}

/* numeric DISPLAY -> alphanumeric: the digits, without the sign */
static void rt_mvna(unsigned char *d, int dl, const unsigned char *s, int sl)
{
    unsigned char t[64];
    int i;
    if (sl > 64)
        sl = 64;
    for (i = 0; i < sl; i++)
        t[i] = (unsigned char)('0' + (s[i] & 15));
    rt_mva(d, dl, t, sl);
}

/* packed or binary -> alphanumeric: its digits, without a sign */
static void rt_mvnx(unsigned char *d, int dl, const unsigned char *s, int sl,
                    int f)
{
    unsigned char t[20];
    rtn v = rt_gzx(s, sl, f);
    unsigned long long u = (unsigned long long)(v < 0 ? -v : v);
    int i, k = RT_DIG(f);
    for (i = k - 1; i >= 0; i--) {
        t[i] = (unsigned char)('0' + u % 10);
        u /= 10;
    }
    rt_mva(d, dl, t, k);
}

static void rt_mvanv(unsigned char *d, int dl, int sgn, int s,
                     const unsigned char *src, int sl);

/* alphanumeric -> numeric DISPLAY: an unsigned integer, right aligned */
static void rt_mvan(unsigned char *d, int dl, int sgn, const unsigned char *s,
                    int sl)
{
    int i;
    if (sgn > 1) {
        rt_mvanv(d, dl, sgn, 0, s, sl);
        return;
    }
    for (i = 0; i < dl; i++) {
        int k = sl - dl + i;
        d[i] = k >= 0 ? s[k] : '0';
    }
}

/* alphanumeric -> numeric DISPLAY with s decimal places, as GnuCOBOL
   reads it: skip leading spaces, take a sign, line the digits up on the
   decimal point, and stop at the first character that is not a digit,
   space or comma */
static void rt_mvanv(unsigned char *d, int dl, int sgn, int s,
                     const unsigned char *src, int sl)
{
    const unsigned char *p = src, *e = src + sl;
    unsigned char *q = d, *qe = d + dl;
    int neg = 0, count = 0, size = dl - s, dots = 0;
    if (sgn > 1) {
        /* packed or binary: read it as a signed DISPLAY item first */
        unsigned char t[20];
        int k = RT_DIG(sgn);
        rt_mvanv(t, k, 1, s, src, sl);
        rt_sz(d, dl, sgn | RT_MV, rt_gz(t, k, 1));
        return;
    }
    memset(d, '0', (size_t)dl);
    while (p < e && *p == ' ')
        p++;
    if (p < e && (*p == '+' || *p == '-'))
        neg = *p++ == '-';
    for (src = p; src < e && *src != '.'; src++)
        if (*src >= '0' && *src <= '9')
            count++;
    if (count < size)
        q += size - count;
    else
        while (count-- > size) {
            while (p < e && !(*p >= '0' && *p <= '9'))
                p++;
            if (p < e)
                p++;
        }
    for (; p < e && q < qe; p++) {
        if (*p >= '0' && *p <= '9')
            *q++ = *p;
        else if (*p == '.') {
            if (dots++ > 0)
                break;
        } else if (*p != ' ' && *p != ',')
            break;
    }
    if (sgn && neg && dl > 0)
        d[dl - 1] = (unsigned char)(0x70 | (d[dl - 1] & 15));
}

static void rt_fill(unsigned char *d, int dl, int c)
{
    memset(d, c, (size_t)dl);
}

static void rt_fillall(unsigned char *d, int dl, const unsigned char *s,
                       int sl)
{
    int i;
    for (i = 0; i < dl; i++)
        d[i] = s[i % sl];
}

/* ---- comparisons ---- */

static int rt_cmpa(const unsigned char *a, int al, const unsigned char *b,
                   int bl)
{
    int i, n = al > bl ? al : bl;
    for (i = 0; i < n; i++) {
        int x = i < al ? a[i] : ' ';
        int y = i < bl ? b[i] : ' ';
        if (x != y)
            return x < y ? -1 : 1;
    }
    return 0;
}

static int rt_cmpf(const unsigned char *a, int al, int c)
{
    int i;
    for (i = 0; i < al; i++)
        if (a[i] != c)
            return a[i] < c ? -1 : 1;
    return 0;
}

static int rt_cmpall(const unsigned char *a, int al, const unsigned char *s,
                     int sl)
{
    int i;
    for (i = 0; i < al; i++) {
        int y = s[i % sl];
        if (a[i] != y)
            return a[i] < y ? -1 : 1;
    }
    return 0;
}

static int rt_cmpn(rtn a, rtn b)
{
    return a < b ? -1 : a > b ? 1 : 0;
}

static int rt_isnum(const unsigned char *p, int n, int sgn)
{
    int i;
    if (sgn > 1) {
        if (RT_USE(sgn) != 1)
            return 1;
        for (i = 0; i < n; i++) {
            int hi = p[i] >> 4, lo = p[i] & 15;
            if (hi > 9)
                return 0;
            if (i < n - 1 ? lo > 9
                          : (sgn & 1) ? lo < 0xC || lo == 0xE : lo != 0xF)
                return 0;
        }
        return 1;
    }
    for (i = 0; i < n; i++) {
        unsigned char c = p[i];
        if (c >= '0' && c <= '9')
            continue;
        if (sgn && i == n - 1 && c >= 'p' && c <= 'y')
            continue;
        return 0;
    }
    return 1;
}

static int rt_isalpha(const unsigned char *p, int n)
{
    int i;
    for (i = 0; i < n; i++) {
        unsigned char c = p[i];
        if (!(c == ' ' || (c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z')))
            return 0;
    }
    return 1;
}

/* ---- STRING, UNSTRING, INSPECT ---- */

static int rt_ovf;          /* the last STRING or UNSTRING overflowed */

/* a figurative constant as one byte: SPACE is rt_fb(32) */
static const unsigned char *rt_fb(int c)
{
    static unsigned char b[256];
    b[c] = (unsigned char)c;
    return &b[c];
}

static int rt_find(const unsigned char *s, int sl, const unsigned char *d,
                   int dl)
{
    int i;
    if (dl <= 0)
        return -1;
    for (i = 0; i + dl <= sl; i++)
        if (memcmp(s + i, d, (size_t)dl) == 0)
            return i;
    return -1;
}

/* STRING: rt_ssb sets up the receiving item and pointer, rt_ssq queues
   a sending item, rt_ssd sends the queued items, each up to its first
   delimiter (or whole, DELIMITED BY SIZE, when dl < 0) */
static unsigned char *rt_sdst;
static int rt_sdl, rt_sqn;
static rtn rt_ssp;
static const unsigned char *rt_sq[64];
static int rt_sql[64];

static void rt_ssb(unsigned char *d, int dl, rtn p)
{
    rt_sdst = d;
    rt_sdl = dl;
    rt_ssp = p;
    rt_sqn = 0;
    rt_ovf = p < 1 || p > dl;
}

static void rt_ssq(const unsigned char *s, int sl)
{
    if (rt_sqn == 64)
        rt_fatal("STRING with more than 64 sending items");
    rt_sq[rt_sqn] = s;
    rt_sql[rt_sqn++] = sl;
}

static void rt_ssd(const unsigned char *d, int dl)
{
    int i, k;
    for (i = 0; i < rt_sqn; i++) {
        int n = rt_sql[i];
        if (dl >= 0) {
            int at = rt_find(rt_sq[i], n, d, dl);
            if (at >= 0)
                n = at;
        }
        for (k = 0; k < n && !rt_ovf; k++) {
            if (rt_ssp > rt_sdl) {
                rt_ovf = 1;
                break;
            }
            rt_sdst[rt_ssp - 1] = rt_sq[i][k];
            rt_ssp++;
        }
    }
    rt_sqn = 0;
}

/* UNSTRING: rt_usclr and rt_usd set up the delimiters, rt_usb the
   sending item and pointer; each rt_usn finds the next field (rt_usf,
   rt_usfl) and the delimiter that ended it (rt_usdp, rt_usdl) for one
   receiving item, and rt_use sets rt_ovf when characters are left */
static const unsigned char *rt_us, *rt_usf, *rt_usdp;
static int rt_usl, rt_usfl, rt_usdl, rt_udn;
static rtn rt_usp, rt_ust;
static const unsigned char *rt_ud[32];
static int rt_udl[32], rt_uda[32];

static void rt_usclr(void)
{
    rt_udn = 0;
}

static void rt_usd(const unsigned char *d, int dl, int all)
{
    if (rt_udn == 32)
        rt_fatal("UNSTRING with more than 32 delimiters");
    rt_ud[rt_udn] = d;
    rt_udl[rt_udn] = dl;
    rt_uda[rt_udn++] = all;
}

static void rt_usb(const unsigned char *s, int sl, rtn p)
{
    rt_us = s;
    rt_usl = sl;
    rt_usp = p;
    rt_ust = 0;
    rt_ovf = p < 1 || p > sl;
}

static int rt_usn(void)
{
    int start, i, j;
    if (rt_ovf || rt_usp > rt_usl)
        return 0;
    start = (int)rt_usp - 1;
    for (i = start; i < rt_usl; i++)
        for (j = 0; j < rt_udn; j++) {
            int dl = rt_udl[j], next;
            if (dl <= 0 || i + dl > rt_usl
                || memcmp(rt_us + i, rt_ud[j], (size_t)dl) != 0)
                continue;
            rt_usf = rt_us + start;
            rt_usfl = i - start;
            rt_usdp = rt_ud[j];
            rt_usdl = dl;
            next = i + dl;
            if (rt_uda[j])
                while (next + dl <= rt_usl
                       && memcmp(rt_us + next, rt_ud[j], (size_t)dl) == 0)
                    next += dl;
            rt_usp = next + 1;
            rt_ust++;
            return 1;
        }
    rt_usf = rt_us + start;
    rt_usfl = rt_usl - start;
    rt_usdp = rt_us;
    rt_usdl = 0;
    rt_usp = rt_usl + 1;
    rt_ust++;
    return 1;
}

static void rt_use(void)
{
    if (!rt_ovf && rt_usp <= rt_usl)
        rt_ovf = 1;
}

/* INSPECT: rt_ib names the item, rt_it adds a TALLYING phrase and rt_ir
   a REPLACING phrase (kind 0 CHARACTERS, 1 ALL, 2 LEADING, 3 FIRST, each
   with its BEFORE and AFTER INITIAL operands, 0 when absent), and
   rt_irun runs the tallying, then the replacing, left to right */
struct rt_iop {
    int kind, rep, pl, rl, lo, hi, live;
    const unsigned char *p, *r;
    unsigned char *c;
    int cl, cf, cs;
    rtn n;
};
static struct rt_iop rt_io[32];
static int rt_ion;
static unsigned char *rt_ip;
static int rt_ipl;

static void rt_ib(unsigned char *p, int pl)
{
    rt_ip = p;
    rt_ipl = pl;
    rt_ion = 0;
}

/* the part of the item between AFTER INITIAL a and BEFORE INITIAL b */
static void rt_irange(int *lo, int *hi, const unsigned char *b, int bl,
                      const unsigned char *a, int al)
{
    *lo = 0;
    *hi = rt_ipl;
    if (a) {
        int at = rt_find(rt_ip, rt_ipl, a, al);
        *lo = at < 0 ? rt_ipl : at + al;
    }
    if (b) {
        int at = rt_find(rt_ip + *lo, rt_ipl - *lo, b, bl);
        if (at >= 0)
            *hi = *lo + at;
    }
}

static struct rt_iop *rt_iadd(int kind, const unsigned char *p, int pl,
                              const unsigned char *b, int bl,
                              const unsigned char *a, int al)
{
    struct rt_iop *o;
    if (rt_ion == 32)
        rt_fatal("INSPECT with more than 32 phrases");
    o = &rt_io[rt_ion++];
    memset(o, 0, sizeof *o);
    o->kind = kind;
    o->p = p;
    o->pl = kind == 0 ? 1 : pl;
    rt_irange(&o->lo, &o->hi, b, bl, a, al);
    return o;
}

static void rt_it(unsigned char *c, int cl, int cf, int cs, int kind,
                  const unsigned char *p, int pl, const unsigned char *b,
                  int bl, const unsigned char *a, int al)
{
    struct rt_iop *o = rt_iadd(kind, p, pl, b, bl, a, al);
    o->c = c;
    o->cl = cl;
    o->cf = cf;
    o->cs = cs;
}

static void rt_ir(int kind, const unsigned char *p, int pl,
                  const unsigned char *r, int rl, const unsigned char *b,
                  int bl, const unsigned char *a, int al)
{
    struct rt_iop *o = rt_iadd(kind, p, pl, b, bl, a, al);
    o->rep = 1;
    o->r = r;
    o->rl = rl;
}

static void rt_ipass(int rep)
{
    int i = 0, k, j;
    for (k = 0; k < rt_ion; k++)
        rt_io[k].live = 1;
    while (i < rt_ipl) {
        int hit = -1;
        for (k = 0; k < rt_ion && hit < 0; k++) {
            struct rt_iop *o = &rt_io[k];
            if (o->rep != rep || !o->live || i < o->lo || i >= o->hi)
                continue;
            if (o->kind == 0 || (i + o->pl <= o->hi
                                 && memcmp(rt_ip + i, o->p,
                                           (size_t)o->pl) == 0))
                hit = k;
            else if (o->kind == 2)
                o->live = 0;
        }
        if (hit < 0) {
            i++;
            continue;
        }
        for (j = 0; j < rt_ion; j++)
            if (j != hit && rt_io[j].kind == 2 && i >= rt_io[j].lo
                && i < rt_io[j].hi)
                rt_io[j].live = 0;
        {
            struct rt_iop *o = &rt_io[hit];
            if (rep) {
                for (j = 0; j < o->pl; j++)
                    rt_ip[i + j] = o->r[o->rl == o->pl ? j : 0];
            } else
                o->n++;
            if (o->kind == 3)
                o->live = 0;
            i += o->pl;
        }
    }
}

static void rt_irun(void)
{
    int k, s;
    rt_ipass(0);
    for (k = 0; k < rt_ion; k++)
        if (!rt_io[k].rep) {
            rtn n = rt_io[k].n;
            for (s = 0; s < rt_io[k].cs; s++)
                n = rt_mul(n, 10);
            rt_sz(rt_io[k].c, rt_io[k].cl, rt_io[k].cf,
                  rt_add(rt_gz(rt_io[k].c, rt_io[k].cl, rt_io[k].cf), n));
        }
    rt_ipass(1);
}

/* INSPECT ... CONVERTING f TO t (kind is unused) */
static void rt_icv(int kind, const unsigned char *f, int fl,
                   const unsigned char *t, int tl, const unsigned char *b,
                   int bl, const unsigned char *a, int al)
{
    int lo, hi, i, k;
    (void)kind;
    rt_irange(&lo, &hi, b, bl, a, al);
    for (i = lo; i < hi; i++)
        for (k = 0; k < fl; k++)
            if (rt_ip[i] == f[k]) {
                rt_ip[i] = t[tl == fl ? k : 0];
                break;
            }
}

/* ---- DISPLAY ---- */

static void rt_disp(const unsigned char *p, int n)
{
    fwrite(p, 1, (size_t)n, stdout);
}

static void rt_dispsn(const unsigned char *p, int n)
{
    int i;
    putchar(n > 0 && (p[n - 1] & 0xF0) == 0x70 ? '-' : '+');
    for (i = 0; i < n; i++)
        putchar('0' + (p[i] & 15));
}

/* a numeric DISPLAY item with s decimal places: [sign] digits, with the
   decimal point in its place */
static void rt_dispd(const unsigned char *p, int n, int sgn, int s)
{
    int i;
    if (sgn > 1) {
        /* packed or binary: as many digits as its PICTURE, or for COMP-5
           and the like as many as its size can hold */
        char t[24];
        rtn v = rt_gzx(p, n, sgn);
        int neg = (sgn & 1) && v < 0;
        unsigned long long u = !(sgn & 1) && RT_USE(sgn) == 3
            ? rt_gbits(p, n, 0)
            : (unsigned long long)(neg ? -v : v);
        int k = RT_USE(sgn) != 3 ? RT_DIG(sgn)
                : n == 1 ? 3 : n == 2 ? 5 : n == 4 ? 10 : 20;
        if (sgn & 1)
            putchar(neg ? '-' : '+');
        for (i = k - 1; i >= 0; i--) {
            t[i] = (char)('0' + u % 10);
            u /= 10;
        }
        for (i = 0; i < k; i++) {
            if (i == k - s)
                putchar('.');
            putchar(t[i]);
        }
        return;
    }
    if (sgn)
        putchar(n > 0 && (p[n - 1] & 0xF0) == 0x70 ? '-' : '+');
    for (i = 0; i < n; i++) {
        if (i == n - s)
            putchar('.');
        putchar('0' + (p[i] & 15));
    }
}

static void rt_disps(const char *s)
{
    fputs(s, stdout);
}

static void rt_nl(void)
{
    putchar('\n');
}

/* ---- LINE SEQUENTIAL files ---- */

struct rt_file {
    const char *name;
    FILE *f;
};

static void rt_open(struct rt_file *f, const char *mode)
{
    if (f->f)
        rt_fatal("OPEN of a file that is already open");
    f->f = fopen(f->name, mode);
    if (!f->f) {
        fflush(stdout);
        fprintf(stderr, "ourobol runtime: cannot open %s\n", f->name);
        exit(70);
    }
    rt_st = 0;
}

static void rt_close(struct rt_file *f)
{
    if (f->f)
        fclose(f->f);
    f->f = 0;
    rt_st = 0;
}

/* Reads one line into the record, space-padded. A line longer than the
   record is cut, and the rest of it skipped, as GnuCOBOL does. */
static void rt_read(struct rt_file *f, unsigned char *rec, int n)
{
    int c, i = 0;
    if (!f->f)
        rt_fatal("READ of a file that is not open");
    c = getc(f->f);
    if (c == EOF) {
        rt_st = 10;
        return;
    }
    while (c != EOF && c != '\n') {
        if (i < n)
            rec[i++] = (unsigned char)c;
        c = getc(f->f);
    }
    if (i > 0 && rec[i - 1] == '\r')
        i--;
    memset(rec + i, ' ', (size_t)(n - i));
    rt_st = 0;
}

/* Writes the record without its trailing spaces, then a newline. */
static void rt_write(struct rt_file *f, const unsigned char *rec, int n)
{
    if (!f->f)
        rt_fatal("WRITE to a file that is not open");
    while (n > 0 && rec[n - 1] == ' ')
        n--;
    fwrite(rec, 1, (size_t)n, f->f);
    putc('\n', f->f);
    rt_st = 0;
}

static void rt_setst(unsigned char *p)
{
    p[0] = (unsigned char)('0' + rt_st / 10);
    p[1] = (unsigned char)('0' + rt_st % 10);
}

static void rt_stop(void)
{
    fflush(stdout);
    exit((int)rt_rc);
}

#endif
