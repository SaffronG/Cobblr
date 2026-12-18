// The Cobblr runtime, compiled into every program. The declarations must match
// RUNTIME in src/codegen.rs.
//
// Values cross into C only as pointers and scalars: an LLVM struct passed by
// value does not follow the C calling convention for a struct.

// `getenv` is standard C; the Windows headers would rather it were not used.
#define _CRT_SECURE_NO_WARNINGS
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

static void schedule(void *handle) {
    handles_push(&ready, handle);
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
        cobblr_coro_resume(future);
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
}

// Run `main`'s task, and the tasks it spawns, until it is done. Tasks left
// over are destroyed, as the program ends.
void cobblr_run(void *main_task) {
    promise_of(main_task)->state |= TASK_SPAWNED;
    schedule(main_task);
    while (!(promise_of(main_task)->state & TASK_DONE)) {
        if (ready.len == 0) {
            cobblr_panic("deadlock: every task is waiting, and nothing will wake one", "<runtime>", 0, 0);
        }
        void *task = ready.items[0];
        memmove(ready.items, ready.items + 1, (size_t)(ready.len - 1) * sizeof(void *));
        ready.len--;
        cobblr_coro_resume(task);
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
    ready = (Handles){0};
    spawned = (Handles){0};
}
