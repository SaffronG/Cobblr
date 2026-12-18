// The Cobblr runtime, compiled into every program. The declarations must match
// RUNTIME in src/codegen.rs.
//
// Values cross into C only as pointers and scalars: an LLVM struct passed by
// value does not follow the C calling convention for a struct.

// `getenv` is standard C; the Windows headers would rather it were not used.
#define _CRT_SECURE_NO_WARNINGS
#ifdef _WIN32
#define WIN32_LEAN_AND_MEAN
#define NOMINMAX
#include <windows.h>
#else
#include <pthread.h>
#include <time.h>
#endif
#include <errno.h>
#include <math.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

_Noreturn void cobblr_panic(const char *message, const char *file, int32_t line,
                            int32_t column) {
    // Show what was printed before the panic first.
    fflush(stdout);
    // The runtime's own panics have no place in the program to point at.
    if (!file) {
        fprintf(stderr, "panic: %s\n", message);
        exit(101);
    }
    fprintf(stderr, "panic: %s\n --> %s:%d:%d\n", message, file, (int)line,
            (int)column);
    exit(101);
}

// A bug in the compiler, not in the program: memory freed twice, or freed
// when it was never allocated.
static _Noreturn void heap_bug(const char *what) {
    fflush(stdout);
    fprintf(stderr, "internal error: %s (this is a bug in the Cobblr compiler)\n",
            what);
    exit(102);
}

// ---------- Memory ----------

// Each allocation starts with a header, so that freeing memory twice is
// caught rather than corrupting the heap, and a count of live allocations,
// so that tests can check that every one is freed.
typedef struct {
    uint64_t magic;
    uint64_t size;
} Header;

#define LIVE 0xC0BB1E0A110CA7EDull
#define FREED 0xDEADC0BB1EF4EE00ull

static int64_t live_allocations = 0;

void *cobblr_alloc(int64_t size) {
    Header *header = malloc(sizeof(Header) + (size_t)size);
    if (!header) {
        fflush(stdout);
        fputs("panic: out of memory\n", stderr);
        exit(101);
    }
    header->magic = LIVE;
    header->size = (uint64_t)size;
    live_allocations++;
    return header + 1;
}

// Freeing null does nothing: a moved-out value is all zeros.
void cobblr_free(void *memory) {
    if (!memory) {
        return;
    }
    Header *header = (Header *)memory - 1;
    if (header->magic != LIVE) {
        heap_bug(header->magic == FREED ? "memory freed twice" : "freed memory that was never allocated");
    }
    header->magic = FREED;
    live_allocations--;
    free(header);
}

static void *cobblr_realloc(void *memory, int64_t size) {
    if (!memory) {
        return cobblr_alloc(size);
    }
    Header *header = (Header *)memory - 1;
    if (header->magic != LIVE) {
        heap_bug("resized memory that is not allocated");
    }
    header = realloc(header, sizeof(Header) + (size_t)size);
    if (!header) {
        fflush(stdout);
        fputs("panic: out of memory\n", stderr);
        exit(101);
    }
    header->size = (uint64_t)size;
    return header + 1;
}

// Called when `main` returns. With COBBLR_CHECK_LEAKS set, as the tests do,
// memory never freed is reported as a compiler bug.
void cobblr_exit(void) {
    fflush(stdout);
    if (live_allocations != 0 && getenv("COBBLR_CHECK_LEAKS")) {
        fprintf(stderr,
                "internal error: %lld allocations were never freed (this is a bug in "
                "the Cobblr compiler)\n",
                (long long)live_allocations);
        exit(102);
    }
}

// ---------- Strings ----------

// The layout of Cobblr's `String`, `{ ptr, i64, i64 }` in LLVM.
typedef struct {
    char *ptr;
    int64_t len;
    int64_t cap;
} String;

static void reserve(String *s, int64_t more) {
    int64_t needed = s->len + more;
    if (needed <= s->cap) {
        return;
    }
    int64_t cap = s->cap < 16 ? 16 : s->cap * 2;
    while (cap < needed) {
        cap *= 2;
    }
    s->ptr = cobblr_realloc(s->ptr, cap);
    s->cap = cap;
}

// Free a String's text and leave it empty, so that dropping it again does
// nothing.
void cobblr_string_drop(String *s) {
    cobblr_free(s->ptr);
    s->ptr = NULL;
    s->len = 0;
    s->cap = 0;
}

// A new String with a copy of the text. Empty text allocates nothing.
void cobblr_string_from(String *out, const char *text, int64_t len) {
    out->ptr = NULL;
    out->len = 0;
    out->cap = 0;
    if (len > 0) {
        reserve(out, len);
        memcpy(out->ptr, text, (size_t)len);
        out->len = len;
    }
}

// Compares bytes, then lengths: negative, zero or positive, like memcmp.
int32_t cobblr_text_compare(const char *a, int64_t a_len, const char *b, int64_t b_len) {
    int64_t shorter = a_len < b_len ? a_len : b_len;
    int result = shorter > 0 ? memcmp(a, b, (size_t)shorter) : 0;
    if (result != 0) {
        return result < 0 ? -1 : 1;
    }
    return a_len < b_len ? -1 : a_len > b_len ? 1 : 0;
}

// ---------- Writing ----------
//
// Each function writes to `out`, a String being built, or to stdout when it
// is null: printing and `++` share them.

// What `eprint` writes to stands for stderr.
#define STDERR_OUT ((String *)1)

void cobblr_write_text(String *out, const char *text, int64_t len) {
    if (!out) {
        fwrite(text, 1, (size_t)len, stdout);
        return;
    }
    if (out == STDERR_OUT) {
        fflush(stdout);
        fwrite(text, 1, (size_t)len, stderr);
        return;
    }
    if (len > 0) {
        reserve(out, len);
        memcpy(out->ptr + out->len, text, (size_t)len);
        out->len += len;
    }
}

static void write_c(String *out, const char *text) {
    cobblr_write_text(out, text, (int64_t)strlen(text));
}

void cobblr_write_int(String *out, int64_t value) {
    char text[32];
    snprintf(text, sizeof text, "%lld", (long long)value);
    write_c(out, text);
}

void cobblr_write_bool(String *out, _Bool value) {
    write_c(out, value ? "true" : "false");
}

// Text in double quotes, with `"`, `\` and control characters escaped as
// they would be written in Cobblr source.
void cobblr_write_quoted(String *out, const char *text, int64_t len) {
    write_c(out, "\"");
    int64_t start = 0;
    for (int64_t i = 0; i < len; i++) {
        unsigned char c = (unsigned char)text[i];
        const char *escape = NULL;
        char hex[8];
        switch (c) {
        case '"': escape = "\\\""; break;
        case '\\': escape = "\\\\"; break;
        case '\n': escape = "\\n"; break;
        case '\t': escape = "\\t"; break;
        case '\r': escape = "\\r"; break;
        case '\0': escape = "\\0"; break;
        default:
            if (c < 0x20 || c == 0x7F) {
                snprintf(hex, sizeof hex, "\\x%02X", c);
                escape = hex;
            }
        }
        if (escape) {
            cobblr_write_text(out, text + start, i - start);
            write_c(out, escape);
            start = i + 1;
        }
    }
    cobblr_write_text(out, text + start, len - start);
    write_c(out, "\"");
}

// Write the fewest digits that read back as the same value, so 0.1 prints as
// 0.1 and not 0.1000000000000000055511151231257827. `is_f32` reads them back
// as an f32, which needs fewer digits.
static void write_shortest(String *out, double value, _Bool is_f32) {
    if (isnan(value)) {
        write_c(out, "NaN");
        return;
    }
    if (isinf(value)) {
        write_c(out, value < 0 ? "-inf" : "inf");
        return;
    }
    // 9 significant digits are always enough for an f32, 17 for an f64.
    int max_digits = is_f32 ? 9 : 17;
    char text[32];
    for (int digits = 1; digits <= max_digits; digits++) {
        snprintf(text, sizeof text, "%.*e", digits - 1, value);
        _Bool same = is_f32 ? strtof(text, NULL) == (float)value
                            : strtod(text, NULL) == value;
        if (same) {
            break;
        }
    }

    // `text` is now like -1.2345e+03. Plain decimals unless that would need
    // many zeros, as in 6.02e+23.
    char *e = strchr(text, 'e');
    int exponent = atoi(e + 1);
    if (exponent < -5 || exponent >= 17) {
        write_c(out, text);
        return;
    }
    // The significant digits, without the sign and the point.
    char digits[32];
    int count = 0;
    for (char *c = text; c < e; c++) {
        if (*c >= '0' && *c <= '9') {
            digits[count++] = *c;
        }
    }
    // At most 17 digits, 5 leading zeros, a sign and a point.
    char result[64];
    int n = 0;
    if (text[0] == '-') {
        result[n++] = '-';
    }
    if (exponent < 0) {
        result[n++] = '0';
        result[n++] = '.';
        for (int i = -1; i > exponent; i--) {
            result[n++] = '0';
        }
        memcpy(result + n, digits, (size_t)count);
        n += count;
    } else {
        // The point goes after exponent + 1 digits, padded with zeros.
        for (int i = 0; i <= exponent || i < count; i++) {
            if (i == exponent + 1) {
                result[n++] = '.';
            }
            result[n++] = i < count ? digits[i] : '0';
        }
    }
    cobblr_write_text(out, result, n);
}

void cobblr_write_float(String *out, double value) {
    write_shortest(out, value, 0);
}

void cobblr_write_f32(String *out, float value) {
    write_shortest(out, value, 1);
}

// Write a character as UTF-8: inside double quotes when `quoted`, escaped as
// it would be written in Cobblr source.
void cobblr_write_char(String *out, int32_t c, _Bool quoted) {
    uint32_t u = (uint32_t)c;
    if (quoted) {
        const char *escape = NULL;
        switch (u) {
        case '\'': escape = "'\\''"; break;
        case '\\': escape = "'\\\\'"; break;
        case '\n': escape = "'\\n'"; break;
        case '\t': escape = "'\\t'"; break;
        case '\r': escape = "'\\r'"; break;
        case 0: escape = "'\\0'"; break;
        }
        if (escape) {
            write_c(out, escape);
            return;
        }
        write_c(out, "'");
    }
    char bytes[4];
    int n;
    if (u < 0x80) {
        bytes[0] = (char)u;
        n = 1;
    } else if (u < 0x800) {
        bytes[0] = (char)(0xC0 | (u >> 6));
        bytes[1] = (char)(0x80 | (u & 0x3F));
        n = 2;
    } else if (u < 0x10000) {
        bytes[0] = (char)(0xE0 | (u >> 12));
        bytes[1] = (char)(0x80 | ((u >> 6) & 0x3F));
        bytes[2] = (char)(0x80 | (u & 0x3F));
        n = 3;
    } else {
        bytes[0] = (char)(0xF0 | (u >> 18));
        bytes[1] = (char)(0x80 | ((u >> 12) & 0x3F));
        bytes[2] = (char)(0x80 | ((u >> 6) & 0x3F));
        bytes[3] = (char)(0x80 | (u & 0x3F));
        n = 4;
    }
    cobblr_write_text(out, bytes, n);
    if (quoted) {
        write_c(out, "'");
    }
}

// ---------- Text by position ----------

// The character starting at `*pos`, moving `*pos` past it. Cobblr text is
// always valid UTF-8, as it comes from source files and from characters.
int32_t cobblr_next_char(const char *text, int64_t len, int64_t *pos) {
    const unsigned char *p = (const unsigned char *)text + *pos;
    int64_t left = len - *pos;
    uint32_t c = p[0];
    int n = 1;
    if (c >= 0xF0 && left >= 4) {
        c = ((c & 0x07) << 18) | ((p[1] & 0x3Fu) << 12) | ((p[2] & 0x3Fu) << 6) | (p[3] & 0x3Fu);
        n = 4;
    } else if (c >= 0xE0 && left >= 3) {
        c = ((c & 0x0F) << 12) | ((p[1] & 0x3Fu) << 6) | (p[2] & 0x3Fu);
        n = 3;
    } else if (c >= 0xC0 && left >= 2) {
        c = ((c & 0x1F) << 6) | (p[1] & 0x3Fu);
        n = 2;
    }
    *pos += n;
    return (int32_t)c;
}

static _Bool is_boundary(const char *text, int64_t len, int64_t at) {
    return at == 0 || at == len || (at > 0 && at < len && ((unsigned char)text[at] & 0xC0) != 0x80);
}

// Check the byte range `start..end` of some text for `s[start..end]`.
void cobblr_check_slice(const char *text, int64_t len, int64_t start, int64_t end,
                        const char *file, int32_t line, int32_t column) {
    char message[160];
    if (start < 0 || end < start || end > len) {
        snprintf(message, sizeof message,
                 "byte range %lld..%lld is out of bounds for text of length %lld",
                 (long long)start, (long long)end, (long long)len);
        cobblr_panic(message, file, line, column);
    }
    int64_t bad = !is_boundary(text, len, start) ? start : !is_boundary(text, len, end) ? end : -1;
    if (bad >= 0) {
        snprintf(message, sizeof message, "byte %lld is inside a character, not between two",
                 (long long)bad);
        cobblr_panic(message, file, line, column);
    }
}

// ---------- Vec ----------

// The layout of Cobblr's `Vec`, `{ ptr, i64, i64 }` in LLVM: the items, how
// many there are, and how many fit.
typedef struct {
    char *ptr;
    int64_t len;
    int64_t cap;
} Vec;

_Noreturn void cobblr_panic_index(int64_t index, int64_t len, const char *file, int32_t line,
                                  int32_t column) {
    char message[128];
    snprintf(message, sizeof message, "index out of bounds: the length is %lld but the index is %lld",
             (long long)len, (long long)index);
    cobblr_panic(message, file, line, column);
}

// Make room for `more` items of `size` bytes after the last.
void cobblr_vec_reserve(Vec *v, int64_t more, int64_t size) {
    int64_t needed = v->len + more;
    if (needed <= v->cap || size == 0) {
        if (size == 0 && v->cap < needed) {
            v->cap = needed;
        }
        return;
    }
    int64_t cap = v->cap < 4 ? 4 : v->cap * 2;
    while (cap < needed) {
        cap *= 2;
    }
    v->ptr = cobblr_realloc(v->ptr, cap * size);
    v->cap = cap;
}

// Free the items' memory, once the items themselves have been dropped.
void cobblr_vec_free(Vec *v) {
    cobblr_free(v->ptr);
    v->ptr = NULL;
    v->len = 0;
    v->cap = 0;
}

// Open a gap at `index`, which may be the length, and return where the new
// item goes.
void *cobblr_vec_insert(Vec *v, int64_t index, int64_t size, const char *file, int32_t line,
                        int32_t column) {
    if (index < 0 || index > v->len) {
        char message[128];
        snprintf(message, sizeof message,
                 "insertion index is %lld, but the length is %lld", (long long)index,
                 (long long)v->len);
        cobblr_panic(message, file, line, column);
    }
    cobblr_vec_reserve(v, 1, size);
    char *at = v->ptr + index * size;
    if (size > 0) {
        memmove(at + size, at, (size_t)((v->len - index) * size));
    }
    v->len++;
    return at;
}

// Copy the item at `index` to `out`, and close the gap it leaves.
void cobblr_vec_remove(Vec *v, int64_t index, int64_t size, void *out, const char *file,
                       int32_t line, int32_t column) {
    if (index < 0 || index >= v->len) {
        cobblr_panic_index(index, v->len, file, line, column);
    }
    char *at = v->ptr + index * size;
    if (size > 0) {
        memcpy(out, at, (size_t)size);
        memmove(at, at + size, (size_t)((v->len - index - 1) * size));
    }
    v->len--;
}

// A closure's environment: how many copies of the function value share
// it, how to drop what it captured, and then the captured variables.
// A named function's value has none: a null pointer.
typedef struct {
    int64_t count;
    void (*drop)(void *env);
} Env;

void cobblr_env_retain(Env *env) {
    if (env) {
        env->count++;
    }
}

// The last copy dropped drops what was captured, and frees the memory.
void cobblr_env_release(Env *env) {
    if (env && --env->count == 0) {
        env->drop(env);
        cobblr_free(env);
    }
}

// Reverse `len` items of `size` bytes, in place.
void cobblr_reverse(void *items, int64_t len, int64_t size) {
    char *low = items;
    char *high = (char *)items + (len - 1) * size;
    for (; size > 0 && low < high; low += size, high -= size) {
        for (int64_t i = 0; i < size; i++) {
            char byte = low[i];
            low[i] = high[i];
            high[i] = byte;
        }
    }
}

// Check that `split_at_mut(at)` splits `len` items.
void cobblr_check_split(int64_t len, int64_t at, const char *file, int32_t line, int32_t column) {
    if (at < 0 || at > len) {
        char message[128];
        snprintf(message, sizeof message, "split index is %lld, but the length is %lld",
                 (long long)at, (long long)len);
        cobblr_panic(message, file, line, column);
    }
}

// Check the range `start..end` of the items of a `Vec` or slice of `len`.
// The pointer is unused, so that the call matches `cobblr_check_slice`.
void cobblr_check_range(const void *items, int64_t len, int64_t start, int64_t end,
                        const char *file, int32_t line, int32_t column) {
    (void)items;
    if (start < 0 || end < start || end > len) {
        char message[160];
        snprintf(message, sizeof message, "range %lld..%lld is out of bounds for length %lld",
                 (long long)start, (long long)end, (long long)len);
        cobblr_panic(message, file, line, column);
    }
}

// ---------- The standard library's functions ----------
//
// Called from Cobblr's `extern fn`s in src/std: only numbers and pointers
// cross, which every platform passes the same way.

// A `BStr`, `{ ptr, i64 }` in LLVM.
typedef struct {
    const char *ptr;
    int64_t len;
} Text;

static int program_argc = 0;
static char **program_argv = NULL;

void cobblr_set_args(int32_t argc, char **argv) {
    program_argc = argc;
    program_argv = argv;
}

int64_t cobblr_arg_count(void) {
    return program_argc;
}

// Append the argument at `index` to `out`.
void cobblr_arg(int64_t index, String *out) {
    if (index >= 0 && index < program_argc) {
        cobblr_write_text(out, program_argv[index], (int64_t)strlen(program_argv[index]));
    }
}

// Text as a C string, which the caller frees.
static char *c_string(const Text *text) {
    char *s = cobblr_alloc(text->len + 1);
    memcpy(s, text->ptr, (size_t)text->len);
    s[text->len] = '\0';
    return s;
}

// Append the environment variable `name` to `out`: 1 if it is set.
int64_t cobblr_env_var(const Text *name, String *out) {
    char *key = c_string(name);
    const char *value = getenv(key);
    cobblr_free(key);
    if (!value) {
        return 0;
    }
    cobblr_write_text(out, value, (int64_t)strlen(value));
    return 1;
}

// Append the next line of stdin to `out`, without its line ending: 0 once
// there are no more.
int64_t cobblr_read_line(String *out) {
    int c = getchar();
    if (c == EOF) {
        return 0;
    }
    while (c != EOF && c != '\n') {
        char byte = (char)c;
        cobblr_write_text(out, &byte, 1);
        c = getchar();
    }
    if (out->len > 0 && out->ptr[out->len - 1] == '\r') {
        out->len--;
    }
    return 1;
}

static void write_error(String *out, const char *what, const Text *path) {
    write_c(out, what);
    write_c(out, " `");
    cobblr_write_text(out, path->ptr, path->len);
    write_c(out, "`: ");
    write_c(out, strerror(errno));
}

// Append the whole of a file to `out`: 0, or else 1 with a message in `out`
// instead.
int64_t cobblr_read_file(const Text *path, String *out) {
    char *name = c_string(path);
    FILE *file = fopen(name, "rb");
    cobblr_free(name);
    if (!file) {
        write_error(out, "cannot read", path);
        return 1;
    }
    char buffer[4096];
    size_t n;
    while ((n = fread(buffer, 1, sizeof buffer, file)) > 0) {
        cobblr_write_text(out, buffer, (int64_t)n);
    }
    int failed = ferror(file);
    fclose(file);
    if (failed) {
        out->len = 0;
        write_error(out, "cannot read", path);
        return 1;
    }
    return 0;
}

// Write `text` as the whole of a file: 0, or else 1 with a message in
// `error`.
int64_t cobblr_write_file(const Text *path, const Text *text, String *error) {
    char *name = c_string(path);
    FILE *file = fopen(name, "wb");
    cobblr_free(name);
    if (!file || fwrite(text->ptr, 1, (size_t)text->len, file) != (size_t)text->len) {
        write_error(error, "cannot write", path);
        if (file) {
            fclose(file);
        }
        return 1;
    }
    fclose(file);
    return 0;
}

// Append `text` to `out` with ASCII letters in upper or lower case.
void cobblr_text_upper(const Text *text, String *out) {
    for (int64_t i = 0; i < text->len; i++) {
        char c = text->ptr[i];
        if (c >= 'a' && c <= 'z') {
            c = (char)(c - 'a' + 'A');
        }
        cobblr_write_text(out, &c, 1);
    }
}

void cobblr_text_lower(const Text *text, String *out) {
    for (int64_t i = 0; i < text->len; i++) {
        char c = text->ptr[i];
        if (c >= 'A' && c <= 'Z') {
            c = (char)(c - 'A' + 'a');
        }
        cobblr_write_text(out, &c, 1);
    }
}

// Read a whole decimal integer, with an optional sign: 1 if it is one and
// fits in 64 bits.
int64_t cobblr_parse_int(const Text *text, int64_t *out) {
    if (text->len == 0 || text->len > 30) {
        return 0;
    }
    char buffer[32];
    memcpy(buffer, text->ptr, (size_t)text->len);
    buffer[text->len] = '\0';
    if (!(buffer[0] == '-' || buffer[0] == '+' || (buffer[0] >= '0' && buffer[0] <= '9'))) {
        return 0;
    }
    char *end;
    errno = 0;
    long long value = strtoll(buffer, &end, 10);
    if (*end != '\0' || errno == ERANGE || end == buffer) {
        return 0;
    }
    *out = (int64_t)value;
    return 1;
}

// Read a whole decimal number: 1 if it is one.
int64_t cobblr_parse_float(const Text *text, double *out) {
    if (text->len == 0 || text->len > 60) {
        return 0;
    }
    char buffer[64];
    memcpy(buffer, text->ptr, (size_t)text->len);
    buffer[text->len] = '\0';
    char c = buffer[0];
    if (!(c == '-' || c == '+' || c == '.' || (c >= '0' && c <= '9'))) {
        return 0;
    }
    char *end;
    double value = strtod(buffer, &end);
    if (*end != '\0' || end == buffer) {
        return 0;
    }
    *out = value;
    return 1;
}

// ---------- Tasks ----------
//
// An `async fn` is an LLVM coroutine; its handle is the future a call gives.
// Its promise starts with what the runtime needs: who waits for it, and
// what state it is in. One thread runs every task: the ready ones in turn,
// each until it awaits something not yet done.

void cobblr_coro_resume(void *handle);
void cobblr_coro_destroy(void *handle);
void *cobblr_coro_promise(void *handle);

typedef struct {
    void *waiter;
    int64_t state;
} Promise;

enum {
    TASK_SPAWNED = 1,  // run by the executor, not driven by an `await`
    TASK_TAKEN = 2,    // its result has been taken
    TASK_DETACHED = 4, // nothing will await it: destroyed when done
    TASK_DONE = 8,
};

static Promise *promise_of(void *handle) {
    return (Promise *)cobblr_coro_promise(handle);
}

// A list of coroutine handles.
typedef struct {
    void **items;
    int64_t len, cap;
} Handles;

static void handles_push(Handles *list, void *handle) {
    if (list->len == list->cap) {
        int64_t cap = list->cap < 8 ? 8 : list->cap * 2;
        void **items = realloc(list->items, (size_t)cap * sizeof(void *));
        if (!items) {
            heap_bug("cannot grow the task list");
        }
        list->items = items;
        list->cap = cap;
    }
    list->items[list->len++] = handle;
}

static void handles_remove(Handles *list, void *handle) {
    int64_t kept = 0;
    for (int64_t i = 0; i < list->len; i++) {
        if (list->items[i] != handle) {
            list->items[kept++] = list->items[i];
        }
    }
    list->len = kept;
}

static Handles ready;   // to resume, oldest first
static Handles spawned; // tasks the executor owns
static Handles running; // the coroutines being resumed, innermost last

static void schedule(void *handle) {
    handles_push(&ready, handle);
}

// Resume a coroutine, which is the one running until it suspends.
static void resume(void *handle) {
    handles_push(&running, handle);
    cobblr_coro_resume(handle);
    running.len--;
}

// The coroutine running now, which is waiting for something to resume it.
static void *current(void) {
    if (running.len == 0) {
        heap_bug("no task is running");
    }
    return running.items[running.len - 1];
}

// ---------- Time ----------

#ifdef _WIN32
static int64_t now_ms(void) {
    return (int64_t)GetTickCount64();
}
#else
static int64_t now_ms(void) {
    struct timespec t;
    clock_gettime(CLOCK_MONOTONIC, &t);
    return (int64_t)t.tv_sec * 1000 + t.tv_nsec / 1000000;
}
#endif

// ---------- Jobs ----------
//
// Reading and writing files and stdin block, so each such job runs on a
// thread of its own while the tasks go on. The coroutine that started it is
// resumed once it is done; one destroyed meanwhile leaves the job to free
// itself.

#ifdef _WIN32
static CRITICAL_SECTION jobs_lock;
static CONDITION_VARIABLE jobs_done_signal;
static int jobs_lock_ready = 0;
static void lock_jobs(void) {
    if (!jobs_lock_ready) {
        InitializeCriticalSection(&jobs_lock);
        InitializeConditionVariable(&jobs_done_signal);
        jobs_lock_ready = 1;
    }
    EnterCriticalSection(&jobs_lock);
}
static void unlock_jobs(void) {
    LeaveCriticalSection(&jobs_lock);
}
static void signal_jobs(void) {
    WakeAllConditionVariable(&jobs_done_signal);
}
// Wait, with the lock held, until signalled or `ms` pass (-1: no limit).
static void wait_jobs(int64_t ms) {
    SleepConditionVariableCS(&jobs_done_signal, &jobs_lock, ms < 0 ? INFINITE : (DWORD)ms);
}
#else
static pthread_mutex_t jobs_lock = PTHREAD_MUTEX_INITIALIZER;
static pthread_cond_t jobs_done_signal = PTHREAD_COND_INITIALIZER;
static void lock_jobs(void) {
    pthread_mutex_lock(&jobs_lock);
}
static void unlock_jobs(void) {
    pthread_mutex_unlock(&jobs_lock);
}
static void signal_jobs(void) {
    pthread_cond_broadcast(&jobs_done_signal);
}
static void wait_jobs(int64_t ms) {
    if (ms < 0) {
        pthread_cond_wait(&jobs_done_signal, &jobs_lock);
        return;
    }
    struct timespec until;
    clock_gettime(CLOCK_REALTIME, &until);
    until.tv_sec += ms / 1000;
    until.tv_nsec += (ms % 1000) * 1000000;
    if (until.tv_nsec >= 1000000000) {
        until.tv_sec++;
        until.tv_nsec -= 1000000000;
    }
    pthread_cond_timedwait(&jobs_done_signal, &jobs_lock, &until);
}
#endif

enum { JOB_READ_FILE, JOB_WRITE_FILE, JOB_READ_LINE };

// A job, and what it gives: its status, and text in `out`, plain memory, as
// the thread cannot use the program's allocator.
typedef struct Job {
    int kind;
    char *path;
    char *text;
    int64_t text_len;
    char *out;
    int64_t out_len, out_cap;
    int64_t status;
    void *handle;     // what to resume, or null once that is destroyed
    int done;
    struct Job *next; // in the list of jobs started and not finished
} Job;

static Job *jobs = NULL;

static void job_write(Job *job, const char *text, int64_t len) {
    if (job->out_len + len > job->out_cap) {
        int64_t cap = job->out_cap < 64 ? 64 : job->out_cap;
        while (cap < job->out_len + len) {
            cap *= 2;
        }
        char *out = realloc(job->out, (size_t)cap);
        if (!out) {
            heap_bug("cannot grow a job's text");
        }
        job->out = out;
        job->out_cap = cap;
    }
    memcpy(job->out + job->out_len, text, (size_t)len);
    job->out_len += len;
}

static void job_error(Job *job, const char *what) {
    job->out_len = 0;
    job_write(job, what, (int64_t)strlen(what));
    job_write(job, " `", 2);
    job_write(job, job->path, (int64_t)strlen(job->path));
    job_write(job, "`: ", 3);
    const char *reason = strerror(errno);
    job_write(job, reason, (int64_t)strlen(reason));
    job->status = 1;
}

static void free_job(Job *job) {
    free(job->path);
    free(job->text);
    free(job->out);
    free(job);
}

static void run_job(Job *job) {
    switch (job->kind) {
    case JOB_READ_FILE: {
        FILE *file = fopen(job->path, "rb");
        if (!file) {
            job_error(job, "cannot read");
            break;
        }
        char buffer[4096];
        size_t n;
        while ((n = fread(buffer, 1, sizeof buffer, file)) > 0) {
            job_write(job, buffer, (int64_t)n);
        }
        if (ferror(file)) {
            job_error(job, "cannot read");
        }
        fclose(file);
        break;
    }
    case JOB_WRITE_FILE: {
        FILE *file = fopen(job->path, "wb");
        if (!file || fwrite(job->text, 1, (size_t)job->text_len, file) != (size_t)job->text_len) {
            job_error(job, "cannot write");
        }
        if (file) {
            fclose(file);
        }
        break;
    }
    case JOB_READ_LINE: {
        int c = getchar();
        if (c == EOF) {
            job->status = 1;
            break;
        }
        while (c != EOF && c != '\n') {
            char byte = (char)c;
            job_write(job, &byte, 1);
            c = getchar();
        }
        if (job->out_len > 0 && job->out[job->out_len - 1] == '\r') {
            job->out_len--;
        }
        break;
    }
    }
    lock_jobs();
    job->done = 1;
    int orphaned = job->handle == NULL;
    if (orphaned) {
        Job **at = &jobs;
        while (*at && *at != job) {
            at = &(*at)->next;
        }
        if (*at) {
            *at = job->next;
        }
    }
    signal_jobs();
    unlock_jobs();
    if (orphaned) {
        free_job(job);
    }
}

#ifdef _WIN32
static DWORD WINAPI job_thread(LPVOID job) {
    run_job((Job *)job);
    return 0;
}
#else
static void *job_thread(void *job) {
    run_job((Job *)job);
    return NULL;
}
#endif

static char *copy_text(const Text *text) {
    char *s = malloc((size_t)text->len + 1);
    if (!s) {
        heap_bug("cannot copy text for a job");
    }
    memcpy(s, text->ptr, (size_t)text->len);
    s[text->len] = '\0';
    return s;
}

// Start a job for the running coroutine, which is resumed once it is done.
static int64_t start_job(Job *job) {
    job->handle = current();
    lock_jobs();
    job->next = jobs;
    jobs = job;
    unlock_jobs();
#ifdef _WIN32
    HANDLE thread = CreateThread(NULL, 0, job_thread, job, 0, NULL);
    if (!thread) {
        heap_bug("cannot start a thread");
    }
    CloseHandle(thread);
#else
    pthread_t thread;
    if (pthread_create(&thread, NULL, job_thread, job) != 0) {
        heap_bug("cannot start a thread");
    }
    pthread_detach(thread);
#endif
    return (int64_t)(intptr_t)job;
}

static Job *new_job(int kind) {
    Job *job = calloc(1, sizeof(Job));
    if (!job) {
        heap_bug("cannot make a job");
    }
    job->kind = kind;
    return job;
}

int64_t cobblr_io_start_read_file(const Text *path) {
    Job *job = new_job(JOB_READ_FILE);
    job->path = copy_text(path);
    return start_job(job);
}

int64_t cobblr_io_start_write_file(const Text *path, const Text *text) {
    Job *job = new_job(JOB_WRITE_FILE);
    job->path = copy_text(path);
    job->text = copy_text(text);
    job->text_len = text->len;
    return start_job(job);
}

int64_t cobblr_io_start_read_line(void) {
    Job *job = new_job(JOB_READ_LINE);
    job->path = copy_text(&(Text){"<stdin>", 7});
    return start_job(job);
}

// A finished job's status, with its text appended to `out`; the job is freed.
int64_t cobblr_io_finish(int64_t id, String *out) {
    Job *job = (Job *)(intptr_t)id;
    cobblr_write_text(out, job->out ? job->out : "", job->out_len);
    int64_t status = job->status;
    free_job(job);
    return status;
}

// Schedule the coroutines whose jobs are done, taking the jobs off the list.
// With nothing ready, wait for one, or until `wait` ms pass (-1: no limit).
// True if a job was still running when this started.
static int collect_jobs(int64_t wait) {
    lock_jobs();
    int any = jobs != NULL;
    if (any && wait != 0) {
        int done = 0;
        for (Job *job = jobs; job; job = job->next) {
            done |= job->done;
        }
        if (!done) {
            wait_jobs(wait);
        }
    }
    Job **at = &jobs;
    while (*at) {
        Job *job = *at;
        if (job->done && job->handle) {
            *at = job->next;
            schedule(job->handle);
        } else {
            at = &job->next;
        }
    }
    unlock_jobs();
    return any;
}

// The coroutine waiting for a job is destroyed: the job frees itself.
static void forget_jobs(void *handle) {
    lock_jobs();
    Job **at = &jobs;
    while (*at) {
        Job *job = *at;
        if (job->handle == handle) {
            job->handle = NULL;
            if (job->done) {
                *at = job->next;
                free_job(job);
                continue;
            }
        }
        at = &job->next;
    }
    unlock_jobs();
}

static void sleep_ms(int64_t ms) {
#ifdef _WIN32
    Sleep((DWORD)ms);
#else
    struct timespec t = {ms / 1000, (ms % 1000) * 1000000};
    nanosleep(&t, NULL);
#endif
}

// Coroutines waiting for a time, in the order they started waiting.
typedef struct {
    void *handle;
    int64_t at;
} Timer;

static Timer *timers = NULL;
static int64_t timer_count = 0, timer_cap = 0;

int64_t cobblr_now_ms(void) {
    return now_ms();
}

// The running coroutine is resumed `ms` milliseconds from now.
void cobblr_timer_start(int64_t ms) {
    if (timer_count == timer_cap) {
        timer_cap = timer_cap < 8 ? 8 : timer_cap * 2;
        timers = realloc(timers, (size_t)timer_cap * sizeof(Timer));
        if (!timers) {
            heap_bug("cannot grow the timer list");
        }
    }
    timers[timer_count++] = (Timer){current(), now_ms() + (ms < 0 ? 0 : ms)};
}

// Schedule every coroutine whose time has come, earliest first. Returns
// how long until the next, or -1 if none waits.
static int64_t fire_timers(void) {
    int64_t now = now_ms();
    for (;;) {
        int64_t first = -1;
        for (int64_t i = 0; i < timer_count; i++) {
            if (timers[i].at <= now && (first < 0 || timers[i].at < timers[first].at)) {
                first = i;
            }
        }
        if (first < 0) {
            break;
        }
        schedule(timers[first].handle);
        memmove(timers + first, timers + first + 1, (size_t)(timer_count - first - 1) * sizeof(Timer));
        timer_count--;
    }
    int64_t wait = -1;
    for (int64_t i = 0; i < timer_count; i++) {
        int64_t left = timers[i].at - now;
        if (wait < 0 || left < wait) {
            wait = left;
        }
    }
    return wait;
}

// ---------- Channels ----------
//
// A channel's values are kept by std::sync, in Cobblr; the runtime only
// knows which coroutines wait for a channel, by its number.

typedef struct {
    void *handle;
    int64_t channel;
} Waiting;

static Waiting *waiting = NULL;
static int64_t waiting_count = 0, waiting_cap = 0;
static int64_t channels_made = 0;

int64_t cobblr_channel_new(void) {
    return ++channels_made;
}

// The running coroutine is resumed when something is sent on `channel`.
void cobblr_channel_wait(int64_t channel) {
    if (waiting_count == waiting_cap) {
        waiting_cap = waiting_cap < 8 ? 8 : waiting_cap * 2;
        waiting = realloc(waiting, (size_t)waiting_cap * sizeof(Waiting));
        if (!waiting) {
            heap_bug("cannot grow the channel list");
        }
    }
    waiting[waiting_count++] = (Waiting){current(), channel};
}

// Something was sent on `channel`: the first coroutine waiting for it goes on.
void cobblr_channel_wake(int64_t channel) {
    for (int64_t i = 0; i < waiting_count; i++) {
        if (waiting[i].channel == channel) {
            schedule(waiting[i].handle);
            memmove(waiting + i, waiting + i + 1, (size_t)(waiting_count - i - 1) * sizeof(Waiting));
            waiting_count--;
            return;
        }
    }
}

static void forget_waiting(void *handle) {
    int64_t kept = 0;
    for (int64_t i = 0; i < waiting_count; i++) {
        if (waiting[i].handle != handle) {
            waiting[kept++] = waiting[i];
        }
    }
    waiting_count = kept;
}

static void forget_timers(void *handle) {
    int64_t kept = 0;
    for (int64_t i = 0; i < timer_count; i++) {
        if (timers[i].handle != handle) {
            timers[kept++] = timers[i];
        }
    }
    timer_count = kept;
}

// Called by a coroutine as it finishes: whoever awaits it can go on.
void cobblr_task_done(void *handle) {
    Promise *p = promise_of(handle);
    p->state |= TASK_DONE;
    if (p->waiter) {
        schedule(p->waiter);
        p->waiter = NULL;
    }
}

// `await future`, in the coroutine `self`: drive a future that no executor
// runs until it is done or waits for something. True if it is done;
// otherwise `self` is resumed when it is.
_Bool cobblr_poll(void *future, void *self) {
    Promise *p = promise_of(future);
    if (!(p->state & (TASK_SPAWNED | TASK_DONE))) {
        resume(future);
    }
    if (p->state & TASK_DONE) {
        return 1;
    }
    p->waiter = self;
    return 0;
}

void *cobblr_spawn(void *future) {
    promise_of(future)->state |= TASK_SPAWNED;
    handles_push(&spawned, future);
    schedule(future);
    return future;
}

// A future dropped without being awaited, or once awaited.
void cobblr_future_drop(void *future) {
    if (future) {
        cobblr_coro_destroy(future);
    }
}

// A task's handle dropped: the task is destroyed if it is done, or else
// finishes on its own.
void cobblr_task_drop(void *task) {
    if (!task) {
        return;
    }
    Promise *p = promise_of(task);
    p->waiter = NULL;
    if (p->state & TASK_DONE) {
        handles_remove(&spawned, task);
        cobblr_coro_destroy(task);
    } else {
        p->state |= TASK_DETACHED;
    }
}

// A coroutine is being destroyed: nothing may resume it now.
void cobblr_forget(void *handle) {
    handles_remove(&ready, handle);
    handles_remove(&spawned, handle);
    forget_timers(handle);
    forget_waiting(handle);
    forget_jobs(handle);
}

// Run `main`'s task, and the tasks it spawns, until it is done. Tasks left
// over are destroyed, as the program ends.
void cobblr_run(void *main_task) {
    promise_of(main_task)->state |= TASK_SPAWNED;
    schedule(main_task);
    while (!(promise_of(main_task)->state & TASK_DONE)) {
        int64_t wait = fire_timers();
        // With nothing ready, wait for a job or the next timer.
        int jobs_running = collect_jobs(ready.len > 0 ? 0 : wait);
        if (ready.len == 0) {
            if (jobs_running) {
                continue;
            }
            if (wait < 0) {
                cobblr_panic("deadlock: every task is waiting, and nothing will wake one", NULL, 0, 0);
            }
            sleep_ms(wait);
            continue;
        }
        void *task = ready.items[0];
        memmove(ready.items, ready.items + 1, (size_t)(ready.len - 1) * sizeof(void *));
        ready.len--;
        resume(task);
        Promise *p = promise_of(task);
        if ((p->state & TASK_DONE) && (p->state & TASK_DETACHED)) {
            handles_remove(&spawned, task);
            cobblr_coro_destroy(task);
        }
    }
    cobblr_coro_destroy(main_task);
    while (spawned.len > 0) {
        void *task = spawned.items[spawned.len - 1];
        cobblr_coro_destroy(task);
    }
    free(ready.items);
    free(spawned.items);
    free(running.items);
    free(timers);
    free(waiting);
    waiting = NULL;
    waiting_count = waiting_cap = 0;
    ready = (Handles){0};
    spawned = (Handles){0};
    running = (Handles){0};
    timers = NULL;
    timer_count = timer_cap = 0;
}
