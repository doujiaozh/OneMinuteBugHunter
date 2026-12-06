#include <windows.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <stdint.h>

#define MAXF 262144
#define MAXH 4096
#define MAXP 300
#define MAXC 4096
#define SL(x) ((x) == ' ' || (x) == '\t' || (x) == '\r' || (x) == '\n')
#define ID(x) (((x) >= 'a' && (x) <= 'z') || ((x) >= 'A' && (x) <= 'Z') || ((x) >= '0' && (x) <= '9') || (x) == '_' || (x) == '$')
#define LOW(x) ((x) | 32)
#define EXT(x) (LOW((x)[0]) == '.' && (LOW((x)[1]) == 'c' || LOW((x)[1]) == 'h' || LOW((x)[1]) == 'g') && ((x)[2] == 0 || LOW((x)[1]) == 'c' || LOW((x)[1]) == 'g'))
#define PRIO(x) ((x) == 1 ? 0 : (x) == 2 ? 1 : (x) == 3 ? 2 : (x) == 4 ? 3 : (x) == 5 ? 4 : (x) == 6 ? 5 : 9)

enum {
    T_NULL = 1,
    T_OVF = 2,
    T_COPY = 3,
    T_FMT = 4,
    T_OVERLAP = 5,
    T_LEAK = 6,
    T_UAF = 7,
    T_UNINIT = 8,
    T_LOOP = 9
};

typedef struct {
    char *p;
    int n;
    int no;
} Lin;

typedef struct {
    int t;
    int ln;
    char f[1024];
    char m[256];
    char c[220];
} Hit;

typedef struct {
    Hit *h;
    int n;
    int cap;
} HV;

typedef struct {
    int id;
    HV v;
} TA;

static char *F[MAXF];
static int NF;
static volatile LONG FI;
static volatile LONG NB;
static volatile LONG NL;
static int NT;
static char ROOT[1024];
static CRITICAL_SECTION CK;

static int fnd(const char *s, const char *q) {
    int i, j, n, m;
    n = (int)strlen(s);
    m = (int)strlen(q);
    if (m == 0 || n < m) return -1;
    for (i = 0; i <= n - m; i++) {
        for (j = 0; j < m; j++) if (s[i + j] != q[j]) break;
        if (j == m) return i;
    }
    return -1;
}

static int fndn(const char *s, int n, const char *q) {
    int i, j, m;
    m = (int)strlen(q);
    if (m == 0 || n < m) return -1;
    for (i = 0; i <= n - m; i++) {
        for (j = 0; j < m; j++) if (s[i + j] != q[j]) break;
        if (j == m) return i;
    }
    return -1;
}

static void trim(char *s) {
    int i, n;
    n = (int)strlen(s);
    while (n > 0 && SL(s[n - 1])) s[--n] = 0;
    i = 0;
    while (s[i] && SL(s[i])) i++;
    if (i) memmove(s, s + i, strlen(s + i) + 1);
}

static int clean(const char *p, int n, char *o, int *blk) {
    int i, j, q, e, k;
    i = 0;
    j = 0;
    q = 0;
    e = 0;
    k = 0;
    while (i < n && j < MAXC - 2) {
        char a = p[i];
        char b = (i + 1 < n) ? p[i + 1] : 0;
        if (*blk) {
            if (a == '*' && b == '/') { *blk = 0; i += 2; continue; }
            i++;
            continue;
        }
        if (q == 0 && a == '/' && b == '/') break;
        if (q == 0 && a == '/' && b == '*') { *blk = 1; i += 2; continue; }
        if (a == '"' || a == '\'') {
            if (q == 0) q = a;
            else if (q == a && e == 0) q = 0;
        }
        if (q && a == '\\' && e == 0) e = 1;
        else e = 0;
        o[j++] = a;
        if (a == '{' || a == '}') k = 1;
        i++;
    }
    o[j] = 0;
    return j;
}

static void add(HV *v, int t, const char *f, int ln, const char *m, const char *c) {
    Hit *x;
    if (v->n >= MAXH) return;
    if (v->n == v->cap) {
        v->cap = v->cap ? v->cap * 2 : 64;
        v->h = (Hit *)realloc(v->h, sizeof(Hit) * v->cap);
    }
    x = &v->h[v->n++];
    x->t = t;
    x->ln = ln;
    strncpy(x->f, f, 1023);
    x->f[1023] = 0;
    strncpy(x->m, m, 255);
    x->m[255] = 0;
    strncpy(x->c, c, 219);
    x->c[219] = 0;
    {
        int i, n = (int)strlen(x->c);
        for (i = 0; i < n; i++) if (x->c[i] == '\r' || x->c[i] == '\n' || x->c[i] == '\t') x->c[i] = ' ';
        while (n > 0 && x->c[n - 1] == ' ') x->c[--n] = 0;
        for (i = 0; i < n; i++) if (x->c[i]) break;
        if (i && i < n) memmove(x->c, x->c + i, n - i + 1);
    }
}

static int eqc(const char *a, const char *b) {
    int i;
    for (i = 0; a[i] && b[i]; i++) if (LOW(a[i]) != LOW(b[i])) return 0;
    return a[i] == 0 && b[i] == 0;
}

static int istype(const char *s) {
    static const char *T[] = {
        "char", "short", "int", "long", "float", "double", "unsigned", "signed",
        "size_t", "ssize_t", "uint8_t", "uint16_t", "uint32_t", "uint64_t",
        "int8_t", "int16_t", "int32_t", "int64_t", "bool", "struct", "FILE",
        "u8", "u16", "u32", "u64", "i8", "i16", "i32", "i64", "usize", "isize",
        0
    };
    char b[32];
    int i, j;
    j = 0;
    while (s[j] && (ID(s[j]) || s[j] == '*')) {
        if (s[j] == '*') break;
        b[j] = s[j];
        j++;
    }
    b[j] = 0;
    for (i = 0; T[i]; i++) if (eqc(b, T[i])) return 1;
    return 0;
}

static int decl(const char *s, char *o) {
    int i, j, n, k;
    char t[512];
    n = (int)strlen(s);
    while (n > 0 && SL(s[n - 1])) n--;
    if (n < 4 || s[n - 1] != ';') return 0;
    if (fndn(s, n, "=") >= 0 || fndn(s, n, "(") >= 0 || fndn(s, n, ")") >= 0) return 0;
    if (fndn(s, n, "typedef") >= 0 || fndn(s, n, "extern") >= 0 || fndn(s, n, "static") >= 0) return 0;
    if (fndn(s, n, "return") >= 0 || fndn(s, n, "case") >= 0 || fndn(s, n, "goto") >= 0) return 0;
    memcpy(t, s, n);
    t[n] = 0;
    trim(t);
    if (!istype(t)) return 0;
    j = -1;
    for (i = 0; i < n; i++) {
        if (!(LOW(s[i]) >= 'a' && LOW(s[i]) <= 'z') && s[i] != '_') continue;
        if (i > 0 && ID(s[i - 1])) continue;
        if (i > 0 && (s[i - 1] == '[' || s[i - 1] == '.' || s[i - 1] == '>')) continue;
        j = i;
    }
    if (j < 0) return 0;
    k = 0;
    while (j + k < n && ID(s[j + k])) { o[k] = s[j + k]; k++; }
    o[k] = 0;
    if (k < 1 || k > 63) return 0;
    if (eqc(o, "char") || eqc(o, "int") || eqc(o, "long") || eqc(o, "short") || eqc(o, "struct") || eqc(o, "FILE")) return 0;
    return 1;
}

static int assign_to(const char *s, const char *v) {
    int i, j, n, m;
    n = (int)strlen(s);
    m = (int)strlen(v);
    for (i = 0; i + m <= n; i++) {
        if (!(i == 0 || !ID(s[i - 1]))) continue;
        for (j = 0; j < m; j++) if (s[i + j] != v[j]) break;
        if (j != m) continue;
        j = i + m;
        while (s[j] && SL(s[j])) j++;
        if (s[j] == '=' && s[j + 1] != '=') return 1;
        if ((s[j] == '+' || s[j] == '-' || s[j] == '*' || s[j] == '/' || s[j] == '%' || s[j] == '&' || s[j] == '|' || s[j] == '^') && s[j + 1] == '=') return 1;
        if (s[j] == '+' && s[j + 1] == '+') return 1;
        if (s[j] == '-' && s[j + 1] == '-') return 1;
        if (s[j] == '[' && fnd(s + j, "]") >= 0 && fnd(s + j, "]") < fnd(s + j, "=")) return 1;
    }
    return 0;
}

static int read_name(const char *s, const char *v) {
    int i, j, n, m, p;
    n = (int)strlen(s);
    m = (int)strlen(v);
    if (fnd(s, "sizeof") >= 0) {
        p = fnd(s, "sizeof");
        if (fnd(s + p, v) >= 0) return 0;
    }
    if (fnd(s, "&") >= 0 && fnd(s, v) >= 0) {
        p = fnd(s, v);
        if (p > 0 && s[p - 1] == '&') return 0;
    }
    for (i = 0; i + m <= n; i++) {
        if (!(i == 0 || !ID(s[i - 1]))) continue;
        for (j = 0; j < m; j++) if (s[i + j] != v[j]) break;
        if (j != m || (i + m < n && ID(s[i + m]))) continue;
        return 1;
    }
    return 0;
}

static int check_null(const Lin *L, int n, int i, const char *v) {
    int j, p, q, m;
    m = (int)strlen(v);
    for (j = i + 1; j <= i + 8 && j < n; j++) {
        const char *s = L[j].p;
        p = fnd(s, v);
        if (p < 0) continue;
        {
            int off = 0;
            while ((q = fnd(s + off, "!")) >= 0) {
                int z = off + q + 1;
                while (s[z] && SL(s[z])) z++;
                if (!strncmp(s + z, v, m) && !ID(s[z + m])) return 1;
                off = z;
            }
        }
        q = p + m;
        while (s[q] && SL(s[q])) q++;
        if ((s[q] == '=' && s[q + 1] == '=') || (s[q] == '!' && s[q + 1] == '=')) {
            q += 2;
            while (s[q] && SL(s[q])) q++;
            if (!strncmp(s + q, v, m)) return 1;
            if (!strncmp(s + q, "NULL", 4) || !strncmp(s + q, "nullptr", 7) || s[q] == '0') return 1;
        }
        if (fnd(s, "assert") >= 0 && fnd(s, v) >= 0 && (fnd(s, "NULL") >= 0 || fnd(s, "!") >= 0)) return 1;
    }
    return 0;
}

static void get_lhs(const char *s, const char *fn, char *o) {
    int i, e, a, b, n;
    e = -1;
    n = (int)strlen(s);
    for (i = 0; i < n; i++) {
        if (s[i] == '=' && (i == 0 || (s[i - 1] != '=' && s[i - 1] != '!' && s[i - 1] != '<' && s[i - 1] != '>' && s[i - 1] != '+' && s[i - 1] != '-' && s[i - 1] != '*' && s[i - 1] != '/' && s[i - 1] != '%' && s[i - 1] != '&' && s[i - 1] != '|' && s[i - 1] != '^')) && s[i + 1] != '=') e = i;
    }
    o[0] = 0;
    if (e < 0) return;
    a = 0;
    while (a < e && SL(s[a])) a++;
    b = e;
    while (b > a && SL(s[b - 1])) b--;
    if (b <= a) return;
    if (fndn(s + a, b - a, "->") >= 0 || fndn(s + a, b - a, ".") >= 0) {
        if (b - a >= 127) b = a + 127;
        memcpy(o, s + a, b - a);
        o[b - a] = 0;
        return;
    }
    for (i = b - 1; i >= a; i--) if (s[i] == '*' || SL(s[i])) break;
    a = i + 1;
    while (a < b && SL(s[a])) a++;
    if (b - a >= 127) b = a + 127;
    memcpy(o, s + a, b - a);
    o[b - a] = 0;
}

static int func_at(const char *s, const char *fn) {
    int p = fnd(s, fn);
    if (p < 0) return 0;
    if (p > 0 && ID(s[p - 1])) return 0;
    p += (int)strlen(fn);
    if (s[p] != '(') return 0;
    return 1;
}

static int fdef(const char *s, int p) {
    int i, d, n;
    n = (int)strlen(s);
    d = 0;
    for (i = p; i < n; i++) {
        if (s[i] == '(') d++;
        if (s[i] == ')') {
            d--;
            if (d == 0) break;
        }
    }
    if (i >= n) return 0;
    i++;
    while (i < n && SL(s[i])) i++;
    if (i < n && s[i] == '{') return fnd(s, "=") < 0;
    return 0;
}

static int isc(const char *p) {
    const char *e = strrchr(p, '.');
    return e && eqc(e, ".c");
}

static int strong_read(const char *s, const char *v) {
    if (fnd(s, v) < 0) return 0;
    if (fnd(s, "return ") >= 0) return 1;
    if (fnd(s, "printf") >= 0 || fnd(s, "kprintf") >= 0 || fnd(s, "fprintf") >= 0) return 1;
    if (fnd(s, "strlen") >= 0 || fnd(s, "puts") >= 0 || fnd(s, "fputs") >= 0 || fnd(s, "fwrite") >= 0) return 1;    if (fnd(s, "free(") >= 0) return 1;
    if (fnd(s, "strcmp") >= 0 || fnd(s, "strncmp") >= 0) return 1;
    return 0;
}

static int arg2(const char *s, int p, char *a, char *b) {
    int i, d, c, n;
    n = (int)strlen(s);
    d = 0;
    c = -1;
    for (i = p; i < n; i++) {
        if (s[i] == '(') d++;
        if (s[i] == ')') {
            d--;
            if (d == 0) break;
        }
        if (s[i] == ',' && d == 1) { c = i; break; }
    }
    if (c < 0) return 0;
    i = p + 1;
    while (i < c && SL(s[i])) i++;
    if (i >= c) return 0;
    {
        int e = c;
        while (e > i && SL(s[e - 1])) e--;
        if (e - i >= 255) e = i + 255;
        memcpy(a, s + i, e - i);
        a[e - i] = 0;
    }
    i = c + 1;
    while (i < n && SL(s[i])) i++;
    if (i >= n || s[i] == ')') return 0;
    {
        int e = i;
        d = 0;
        while (e < n) {
            if (s[e] == '(') d++;
            if (s[e] == ')') {
                if (d == 0) break;
                d--;
            }
            if (s[e] == ',' && d == 0) break;
            e++;
        }
        while (e > i && SL(s[e - 1])) e--;
        if (e - i >= 255) e = i + 255;
        memcpy(b, s + i, e - i);
        b[e - i] = 0;
    }
    return 1;
}

static char baseid(const char *s) {
    int i = 0;
    while (s[i] && !ID(s[i])) i++;
    if (!ID(s[i])) return 0;
    return s[i];
}

static int samebase(const char *a, const char *b) {
    int i = 0, j = 0, n;
    char x[128], y[128];
    while (a[i] && !ID(a[i])) i++;
    n = 0;
    while (a[i] && ID(a[i]) && n < 127) x[n++] = a[i++];
    x[n] = 0;
    while (b[j] && !ID(b[j])) j++;
    n = 0;
    while (b[j] && ID(b[j]) && n < 127) y[n++] = b[j++];
    y[n] = 0;
    return x[0] && eqc(x, y);
}

static void scan_file(const char *path, HV *v) {
    HANDLE h, m;
    char *b;
    int sz;
    int n, i, cnt, cap, pos, ln;
    Lin *L;
    short *D;
    int blk;
    char c[MAXC];
    DWORD hi;
    h = CreateFileA(path, GENERIC_READ, FILE_SHARE_READ | FILE_SHARE_WRITE | FILE_SHARE_DELETE, 0, OPEN_EXISTING, FILE_ATTRIBUTE_NORMAL, 0);
    if (h == INVALID_HANDLE_VALUE) return;
    hi = 0;
    sz = (int)GetFileSize(h, &hi);
    if (hi || sz <= 0 || sz > 16777216) { CloseHandle(h); return; }
    m = CreateFileMappingA(h, 0, PAGE_READONLY, 0, 0, 0);
    if (!m) { CloseHandle(h); return; }
    b = (char *)MapViewOfFile(m, FILE_MAP_READ, 0, 0, 0);
    if (!b) { CloseHandle(m); CloseHandle(h); return; }
    EnterCriticalSection(&CK);
    NB += sz;
    LeaveCriticalSection(&CK);
    n = (int)sz;
    cap = n / 16 + 64;
    L = (Lin *)malloc(sizeof(Lin) * cap);
    cnt = 0;
    pos = 0;
    ln = 1;
    while (pos < n) {
        int s0 = pos;
        while (pos < n && b[pos] != '\n') pos++;
        if (pos > s0 && b[pos - 1] == '\r') L[cnt].n = pos - s0 - 1;
        else L[cnt].n = pos - s0;
        L[cnt].p = b + s0;
        L[cnt].no = ln;
        cnt++;
        if (pos < n) pos++;
        ln++;
        if (cnt >= cap) break;
    }
    EnterCriticalSection(&CK);
    NL += cnt;
    LeaveCriticalSection(&CK);
    D = (short *)malloc(sizeof(short) * (cnt + 8));
    blk = 0;
    {
        int d = 0;
        for (i = 0; i < cnt; i++) {
            D[i] = (short)d;
            clean(L[i].p, L[i].n, c, &blk);
            {
                int j, q = 0, e = 0;
                for (j = 0; c[j]; j++) {
                    if (c[j] == '"' || c[j] == '\'') {
                        if (q == 0) q = c[j];
                        else if (q == c[j] && e == 0) q = 0;
                    }
                    if (q && c[j] == '\\' && e == 0) e = 1;
                    else e = 0;
                    if (q) continue;
                    if (c[j] == '{') d++;
                    if (c[j] == '}') d--;
                }
            }
        }
        D[cnt] = 0;
    }
    blk = 0;
    for (i = 0; i < cnt; i++) {
        const char *s;
        clean(L[i].p, L[i].n, c, &blk);
        trim(c);
        s = c;
        if (!s[0] || s[0] == '#') continue;
        if (func_at(s, "gets") && fnd(s, ":") < 0 && fnd(s, "fgets") < 0) add(v, T_COPY, path, L[i].no, "gets has no destination bound", s);
        if (func_at(s, "strcpy") || func_at(s, "strcat")) {
            char a[256], d[256];
            int p = fnd(s, "strcpy");
            const char *fn = "strcpy";
            if (p < 0) { p = fnd(s, "strcat"); fn = "strcat"; }
            if (p >= 0 && !fdef(s, p + (int)strlen(fn)) && arg2(s, p + (int)strlen(fn), a, d)) {
                if (d[0] != '"' && d[0] != '\'' && !eqc(d, "NULL")) {
                    if (samebase(a, d)) add(v, T_OVERLAP, path, L[i].no, "overlapping source and destination in strcpy/strcat", s);
                    else if (fnd(a, "->") < 0 && fnd(a, ".") < 0) add(v, T_COPY, path, L[i].no, "unbounded string copy from variable source", s);
                }
            }
        }
        if (func_at(s, "sprintf") || func_at(s, "vsprintf")) {
            char a[256], d[256];
            int p = fnd(s, "sprintf");
            if (p < 0) p = fnd(s, "vsprintf");
            if (p >= 0 && arg2(s, p + (fnd(s, "vsprintf") == p ? 8 : 7), a, d)) {
                if (fnd(d, "%s") >= 0) add(v, T_FMT, path, L[i].no, "sprintf with unbounded %s", s);
            }
        }
        if (func_at(s, "malloc") || func_at(s, "calloc") || func_at(s, "realloc") || func_at(s, "strdup") || func_at(s, "fopen")) {
            char fn[16], lhs[128];
            int p, q;
            fn[0] = 0;
            if (func_at(s, "malloc")) strcpy(fn, "malloc");
            else if (func_at(s, "calloc")) strcpy(fn, "calloc");
            else if (func_at(s, "realloc")) strcpy(fn, "realloc");
            else if (func_at(s, "strdup")) strcpy(fn, "strdup");
            else strcpy(fn, "fopen");
            p = fnd(s, fn);
            q = p + (int)strlen(fn);
            if (p >= 0 && !(fnd(s, "if") >= 0 && fnd(s, "if") < p)) {
                get_lhs(s, fn, lhs);
                if (lhs[0] && !check_null(L, cnt, i, lhs)) {
                    int j, u, done;
                    done = 0;
                    for (j = i + 1; j <= i + 6 && j < cnt; j++) {
                        char z[MAXC];
                        int zb = blk;
                        clean(L[j].p, L[j].n, z, &zb);
                        trim(z);
                        if (!z[0]) continue;
                        if (fnd(z, lhs) < 0) continue;
                        if (fnd(z, "==") >= 0 || fnd(z, "!=") >= 0 || fnd(z, "return") >= 0 || fnd(z, "free(") >= 0 || fnd(z, "fclose(") >= 0) continue;
                        if (fnd(z, "if") >= 0 || fnd(z, "!") >= 0 || fnd(z, "NULL") >= 0 || fnd(z, "assert") >= 0 || fnd(z, "?") >= 0) continue;
                        u = fnd(z, lhs);
                        if (u >= 0) {
                            char nx = z[u + (int)strlen(lhs)];
                            if (nx == '-' || nx == '[' || nx == '.' || nx == ')' || nx == '+' || nx == ' ' || nx == ',' || nx == 0) {
                                add(v, T_NULL, path, L[j].no, "allocation/stream result used before null check", z);
                                done = 1;
                                break;
                            }
                        }
                    }
                    (void)done;
                }
            }
            if (eqc(fn, "malloc") || eqc(fn, "calloc") || eqc(fn, "realloc")) {
                char a[1024];
                int p2, e, d, hasx, hasv;
                p2 = fnd(s, fn) + (int)strlen(fn);
                e = p2;
                d = 0;
                while (s[e]) {
                    if (s[e] == '(') d++;
                    if (s[e] == ')') { if (d == 0) break; d--; }
                    e++;
                }
                if (e > p2 + 1) {
                    int z;
                    if (e - p2 - 1 > 1023) e = p2 + 1 + 1023;
                    memcpy(a, s + p2 + 1, e - p2 - 1);
                    a[e - p2 - 1] = 0;
                    hasx = fnd(a, "*") >= 0;
                    hasv = 0;
                    for (z = 0; a[z]; z++) if ((a[z] >= 'a' && a[z] <= 'z') || (a[z] >= 'A' && a[z] <= 'Z') || a[z] == '_') { hasv = 1; break; }
                    if (hasx && hasv && (fnd(a, "+") >= 0 || fnd(a, "-") >= 0) && fnd(s, "SIZE_MAX") < 0 && fnd(a, "sizeof") < 0 && fnd(a, "(void") < 0) add(v, T_OVF, path, L[i].no, "multiplication/addition in allocation size can overflow", s);
                }
            }
        }
        if (func_at(s, "free")) {
            char a[256];
            int p = fnd(s, "free(") + 5;
            int e = p;
            while (s[e] && s[e] != ')') e++;
            if (e > p && e - p < 255) {
                int j;
                memcpy(a, s + p, e - p);
                a[e - p] = 0;
                trim(a);
                for (j = i + 1; j <= i + 5 && j < cnt; j++) {
                    char z[MAXC];
                    int zb = blk;
                    clean(L[j].p, L[j].n, z, &zb);
                    trim(z);
                    if (!z[0]) continue;
                    if (fnd(z, "if") >= 0 || fnd(z, "return") >= 0 || fnd(z, "else") >= 0 || fnd(z, "goto") >= 0 || fnd(z, "break") >= 0 || fnd(z, "continue") >= 0 || fnd(z, "}") >= 0) break;
                    if (assign_to(z, a)) break;
                    if (fnd(z, a) < 0) continue;
                    if (fnd(z, "free(") >= 0 && fnd(z, a) >= 0) {
                        add(v, T_UAF, path, L[j].no, "double free", z);
                        break;
                    }
                    if (fnd(z, "->") >= 0 || fnd(z, "[") >= 0) {
                        add(v, T_UAF, path, L[j].no, "heap object used after free", z);
                        break;
                    }
                }
            }
        }
        if (func_at(s, "fopen")) {
            char lhs[128];
            int p, j, ok, glob;
            get_lhs(s, "fopen", lhs);
            glob = 0;
            for (j = 0; j < i; j++) {
                if (D[j] == 0 && fnd(L[j].p, lhs) >= 0) { glob = 1; break; }
            }
            if (lhs[0] && !glob) {
                ok = 0;
                for (j = i + 1; j < cnt && D[j] > 0; j++) {
                    char z[MAXC];
                    int zb = blk;
                    clean(L[j].p, L[j].n, z, &zb);
                    trim(z);
                    if (fnd(z, lhs) < 0) continue;
                    if (fnd(z, "fclose(") >= 0 || fnd(z, "return") >= 0) { ok = 1; break; }
                    if (fnd(z, "->") >= 0 && fnd(z, "=") >= 0 && fnd(z, lhs) < fnd(z, "=")) { ok = 1; break; }
                }
                if (!ok) add(v, T_LEAK, path, L[i].no, "FILE handle not closed before function end", s);
            }
        }
        if (D[i] > 0 && isc(path) && decl(s, (char *)c + 3000)) {
            char *nm = (char *)c + 3000;
            int j, hit, done, ism;
            hit = -1;
            done = 0;
            ism = 0;
            for (j = i - 1; j >= 0 && j > i - 48; j--) {
                if (fnd(L[j].p, "};") >= 0) break;
                if (fnd(L[j].p, "struct") >= 0 && fnd(L[j].p, "{") >= 0) { ism = 1; break; }
            }
            if (!ism && strlen(nm) > 1) {
                for (j = i + 1; j <= i + 4 && j < cnt; j++) {
                    char z[MAXC];
                    int zb = blk;
                    clean(L[j].p, L[j].n, z, &zb);
                    trim(z);
                    if (!z[0]) continue;
                    if (assign_to(z, nm)) { done = 1; break; }
                    if ((fnd(z, "memset") >= 0 || fnd(z, "strcpy") >= 0 || fnd(z, "sprintf") >= 0 || fnd(z, "snprintf") >= 0 || fnd(z, "strncpy") >= 0 || fnd(z, "fgets") >= 0 || fnd(z, "read_bytes") >= 0 || fnd(z, "fread") >= 0 || fnd(z, "random_bytes") >= 0 || fnd(z, "join_arguments") >= 0 || fnd(z, "recv") >= 0) && fnd(z, nm) >= 0) { done = 1; break; }
                    if (strong_read(z, nm)) { hit = j; break; }
                    if (fnd(z, "&") >= 0 && fnd(z, nm) >= 0 && fnd(z, "(") >= 0) { done = 1; break; }
                    if (fnd(z, nm) >= 0 && fnd(z, "(") >= 0 && fnd(z, "if") >= 0 && fnd(z, "printf") < 0) { done = 1; break; }
                    if (fnd(z, nm) >= 0 && fnd(z, "(") >= 0 && fnd(z, "if") < 0 && fnd(z, "while") < 0 && fnd(z, "return") < 0 && fnd(z, "printf") < 0) { done = 1; break; }
                }
                if (!done && hit == i + 1) add(v, T_UNINIT, path, L[i].no, "local variable used before initialization", L[hit].p);
            }
        }
        if ((fnd(s, "while (1)") >= 0 || fnd(s, "while(1)") >= 0 || fnd(s, "for (;;)") >= 0 || fnd(s, "for(;;)") >= 0 || fnd(s, "while (true)") >= 0) && fnd(s, "{") >= 0) {
            int j, end, stop, stm, pre;
            end = i + 120;
            if (end >= cnt) end = cnt - 1;
            stop = 0;
            stm = 0;
            pre = 0;
            for (j = i - 3; j < i; j++) {
                if (j >= 0 && (fnd(L[j].p, "exit") >= 0 || fnd(L[j].p, "ecall") >= 0 || fnd(L[j].p, "syscall") >= 0 || fnd(L[j].p, "panic") >= 0)) pre = 1;
            }
            for (j = i + 1; j <= end; j++) {
                if (D[j] < D[i] + 1) { end = j; break; }
            }
            for (j = i + 1; j <= end; j++) {
                char z[MAXC];
                int zb = blk;
                clean(L[j].p, L[j].n, z, &zb);
                trim(z);
                if (z[0] && strcmp(z, "}") && strcmp(z, "{")) stm = 1;
                if (fnd(z, "break") >= 0 || fnd(z, "return") >= 0 || fnd(z, "goto") >= 0 || fnd(z, "exit(") >= 0 || fnd(z, "abort(") >= 0 || fnd(z, "panic") >= 0 || fnd(z, "longjmp") >= 0 || fnd(z, "hlt") >= 0 || fnd(z, "wfi") >= 0 || fnd(z, "yield") >= 0 || fnd(z, "sleep") >= 0 || fnd(z, "(") >= 0) { stop = 1; break; }
            }
            if (!stop && stm && !pre) add(v, T_LOOP, path, L[i].no, "loop has no local termination path", s);
        }
    }
    free(D);
    free(L);
    UnmapViewOfFile(b);
    CloseHandle(m);
    CloseHandle(h);
}

static DWORD WINAPI work(void *x) {
    TA *a = (TA *)x;
    for (;;) {
        LONG i;
        EnterCriticalSection(&CK);
        i = FI++;
        LeaveCriticalSection(&CK);
        if (i >= NF) break;
        scan_file(F[i], &a->v);
    }
    return 0;
}

static int skip_dir(const char *n) {
    static const char *S[] = {
        ".git", "node_modules", "venv", ".venv", "site-packages", "dist", "build",
        "target", "obj", "bin", "out", ".next", "coverage", "vendor",
        "__pycache__", ".cache", "resources", "Git", 0
    };
    int i;
    for (i = 0; S[i]; i++) if (eqc(n, S[i])) return 1;
    return 0;
}

static int is_skip_path(const char *p) {
    if (fnd(p, "\\OneMinuteBugHunter\\") >= 0) return 1;
    if (fnd(p, "\\DeepSeekHarness\\resources\\") >= 0) return 1;
    if (fnd(p, "\\node_modules\\") >= 0 || fnd(p, "\\site-packages\\") >= 0) return 1;
    if (fnd(p, "\\venv\\") >= 0 || fnd(p, "\\.venv\\") >= 0) return 1;
    if (fnd(p, "\\.git\\") >= 0) return 1;
    return 0;
}

static int good_ext(const char *n) {
    const char *e = strrchr(n, '.');
    if (!e) return 0;
    if (eqc(e, ".c") || eqc(e, ".cc") || eqc(e, ".cpp") || eqc(e, ".cxx") || eqc(e, ".go")) return 1;
    return 0;
}

static void addfile(const char *p) {
    char *q;
    int n;
    if (NF >= MAXF) return;
    if (is_skip_path(p)) return;
    n = (int)strlen(p);
    q = (char *)malloc(n + 1);
    memcpy(q, p, n + 1);
    F[NF++] = q;
}

static void walk(const char *d) {
    char q[2048];
    WIN32_FIND_DATAA fd;
    HANDLE h;
    sprintf(q, "%s\\*", d);
    h = FindFirstFileA(q, &fd);
    if (h == INVALID_HANDLE_VALUE) return;
    do {
        char p[2048];
        if (fd.cFileName[0] == '.') {
            if (!fd.cFileName[1] || (fd.cFileName[1] == '.' && !fd.cFileName[2])) continue;
        }
        sprintf(p, "%s\\%s", d, fd.cFileName);
        if (is_skip_path(p)) continue;
        if (fd.dwFileAttributes & FILE_ATTRIBUTE_DIRECTORY) {
            if (fd.dwFileAttributes & FILE_ATTRIBUTE_REPARSE_POINT) continue;
            if (skip_dir(fd.cFileName)) continue;
            walk(p);
        } else {
            if (good_ext(fd.cFileName)) addfile(p);
        }
    } while (FindNextFileA(h, &fd));
    FindClose(h);
}

static int cmpH(const void *a, const void *b) {
    const Hit *x = (const Hit *)a;
    const Hit *y = (const Hit *)b;
    int p = PRIO(x->t) - PRIO(y->t);
    if (p) return p;
    p = strcmp(x->f, y->f);
    if (p) return p;
    return x->ln - y->ln;
}

static const char *tn(int t) {
    if (t == T_NULL) return "NULL_DEREF";
    if (t == T_OVF) return "INTEGER_OVERFLOW";
    if (t == T_COPY) return "UNBOUNDED_COPY";
    if (t == T_FMT) return "UNBOUNDED_FORMAT";
    if (t == T_OVERLAP) return "OVERLAP_COPY";
    if (t == T_LEAK) return "RESOURCE_LEAK";
    if (t == T_UAF) return "USE_AFTER_FREE";
    if (t == T_UNINIT) return "UNINITIALIZED_USE";
    return "NONTERMINATING_LOOP";
}

int main(int ac, char **av) {
    SYSTEM_INFO si;
    HANDLE th[64];
    TA *ta[64];
    LARGE_INTEGER f, t0, t1;
    int i, j, k, n, total;
    Hit *all;
    const char *root;
    double ms;
    root = ac > 1 ? av[1] : "F:\\Code";
    strncpy(ROOT, root, 1023);
    ROOT[1023] = 0;
    QueryPerformanceFrequency(&f);
    QueryPerformanceCounter(&t0);
    InitializeCriticalSection(&CK);
    GetSystemInfo(&si);
    NT = (int)si.dwNumberOfProcessors * 2;
    if (NT < 8) NT = 8;
    if (NT > 32) NT = 32;
    walk(ROOT);
    qsort(F, NF, sizeof(char *), (int (__cdecl *)(const void *, const void *))strcmp);
    total = 0;
    for (i = 0; i < NT; i++) {
        ta[i] = (TA *)calloc(1, sizeof(TA));
        ta[i]->id = i;
        th[i] = CreateThread(0, 0, work, ta[i], 0, 0);
    }
    WaitForMultipleObjects(NT, th, TRUE, INFINITE);
    n = 0;
    for (i = 0; i < NT; i++) {
        n += ta[i]->v.n;
        CloseHandle(th[i]);
    }
    all = (Hit *)malloc(sizeof(Hit) * (n ? n : 1));
    k = 0;
    for (i = 0; i < NT; i++) {
        for (j = 0; j < ta[i]->v.n; j++) all[k++] = ta[i]->v.h[j];
    }
    qsort(all, n, sizeof(Hit), cmpH);
    printf("OMBH static scanner\n");
    printf("ROOT %s\n", ROOT);
    printf("FILES %d\n", NF);
    printf("LINES %ld\n", (long)NL);
    printf("BYTES %ld\n", (long)NB);
    printf("THREADS %d\n", NT);
    printf("FINDINGS %d\n\n", n);
    total = n;
    for (i = 0; i < n && i < MAXP; i++) {
        printf("[%d] %s\n", i + 1, tn(all[i].t));
        printf("FILE %s\n", all[i].f);
        printf("LINE %d\n", all[i].ln);
        printf("DETAIL %s\n", all[i].m);
        printf("CODE %s\n\n", all[i].c);
    }
    printf("SUMMARY\n");
    for (i = 1; i <= 9; i++) {
        int z = 0;
        for (j = 0; j < n; j++) if (all[j].t == i) z++;
        if (z) printf("%s %d\n", tn(i), z);
    }
    printf("SHOWN %d\n", n < MAXP ? n : MAXP);
    printf("FINDINGS %d\n", total);
    QueryPerformanceCounter(&t1);
    ms = (double)(t1.QuadPart - t0.QuadPart) * 1000.0 / (double)f.QuadPart;
    printf("TOTAL_MS %.3f\n", ms);
    return 0;
}
