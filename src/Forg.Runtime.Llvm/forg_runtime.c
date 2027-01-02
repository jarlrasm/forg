#define _GNU_SOURCE
#define GC_THREADS
#include <gc.h>
#include <gc/gc_inline.h>
#undef pthread_create
#include <gmp.h>
#include <dirent.h>
#include <errno.h>
#include <fcntl.h>
#include <math.h>
#include <poll.h>
#include <sched.h>
#include <spawn.h>
#include <sys/eventfd.h>
#include <sys/wait.h>
#include <pthread.h>
#include <setjmp.h>
#include <stdarg.h>
#include <stdint.h>
#include <stdio.h>
#include <stdio_ext.h>
#include <stdlib.h>
#include <string.h>
#include <sys/stat.h>
#include <time.h>
#include <unistd.h>

typedef void *V;

enum Kind { K_STR = 1, K_DATA, K_CLOSURE, K_THUNK, K_FLOAT, K_BIG, K_ENV, K_WORLD, K_REF, K_CALL, K_NODE, K_BYTES };

typedef struct { uint32_t kind; int32_t aux; } Head;
typedef struct { uint32_t kind; int32_t cps; int64_t len; char bytes[]; } Str;
typedef struct { uint32_t kind; int32_t tag; Str *name; struct Env *names; int64_t count; V fields[]; } Data;
typedef struct { uint32_t kind; int32_t count; V code; V env[]; } Closure;
typedef struct { uint32_t kind; int32_t state; V code; V value; int64_t count; V env[]; } Thunk;
typedef struct { uint32_t kind; int32_t pad; double value; } Float;
typedef struct { uint32_t kind; int32_t pad; mpz_t value; } Big;
typedef struct Env { uint32_t kind; int32_t pad; int64_t count; V items[]; } Env;
typedef struct { uint32_t kind; int32_t pad; int64_t length; uint8_t data[]; } Bytes;

typedef struct Node Node;
typedef struct NodeList { Node *node; struct NodeList *next; } NodeList;
typedef struct Queue { NodeList *head, *tail; } Queue;
typedef struct { uint32_t kind; int32_t taken; V value; Queue waiting; } Ref;
typedef struct Cleanups { V cleanup; struct Cleanups *next; } Cleanups;
typedef struct CallInfo { uint32_t kind; int32_t cancelled; int64_t id; Str *label; Cleanups *cleanups; Node *end; } CallInfo;
typedef V (*Action)(V *args);
struct Node {
  uint32_t kind; int32_t state; int64_t count; NodeList *dependents; int32_t nodeKind; int32_t epoch; int32_t hasRef;
  V *args; Action action; V value; int64_t deadline; CallInfo *call;
  int64_t id; const char *label; NodeList *graphDeps; CallInfo *graphCall;
};
typedef struct { uint32_t kind; int32_t pad; Node *barrier; NodeList *pending; CallInfo *call; } World;

V forg_apply(V f, V x);
V forg_enter(V thunk);
V forg_force(V v);
V forg_ccode(V self, V x);
V forg_cthunk(V self);

#define IS_INT(v) (((uintptr_t)(v)) & 1)
#define INT_OF(v) (((intptr_t)(v)) >> 1)
#define MK_INT(n) ((V)((((uintptr_t)(n)) << 1) | 1))
#define FORG_TRUE ((V)(uintptr_t)10)
#define FORG_FALSE ((V)(uintptr_t)2)
#define IS_BOOL(v) ((((uintptr_t)(v)) & 7) == 2)
#define IS_IMM(v) ((((uintptr_t)(v)) & 7) != 0)
#define KIND(v) (IS_IMM(v) ? 0u : ((Head *)(v))->kind)
#define SMALL_MAX ((int64_t)0x3FFFFFFFFFFFFFFF)
#define SMALL_MIN (-SMALL_MAX - 1)

static V boolOf(int b) { return b ? FORG_TRUE : FORG_FALSE; }

static void flushAll(void) { fflush(stdout); }

__attribute__((noreturn)) void forg_panic_str(Str *s) {
  fflush(stdout);
  fputs("forg: ", stderr);
  fwrite(s->bytes, 1, (size_t)s->len, stderr);
  fputs("\n", stderr);
  fflush(stderr);
  _exit(1);
}

__attribute__((noreturn)) void forg_panic(const char *message) {
  fflush(stdout);
  fprintf(stderr, "forg: %s\n", message);
  fflush(stderr);
  _exit(1);
}

enum { GRANULE = 16, POOLS = 17, MOST_LISTS = 256, MOST_RUNNERS = 256 };

typedef struct { void *free; int next, count, wanted; void *lists[MOST_LISTS]; } Pool;

typedef struct Runner {
  int32_t id;
  int restartsOff;
  int64_t forceDepth, effects, effectsAtAttempt;
  Thunk **busy;
  int64_t busyCount, busyCapacity;
  jmp_buf *catcher;
  Thunk *deepThunk, *awaited;
  Pool pools[POOLS];
} Runner;

static __thread Runner *me;
static Runner *runners[MOST_RUNNERS + 1];
static int32_t runnerCount;
static pthread_mutex_t refilling = PTHREAD_MUTEX_INITIALIZER;

static void becomeRunner(int32_t id) {
  me = GC_MALLOC_UNCOLLECTABLE(sizeof(Runner));
  if (!me) forg_panic("out of memory");
  me->id = id;
  runners[id] = me;
}

static int severalRunners(void) { return __atomic_load_n(&runnerCount, __ATOMIC_RELAXED) > 1; }

static void fillPool(Pool *pool, size_t granules) {
  pool->wanted = !severalRunners() || pool->wanted == 0 ? 1 : pool->wanted * 2 > MOST_LISTS ? MOST_LISTS : pool->wanted * 2;
  pthread_mutex_lock(&refilling);
  for (int i = 0; i < pool->wanted; i++) {
    pool->lists[i] = GC_malloc_many(granules * GRANULE - 1);
    if (!pool->lists[i]) forg_panic("out of memory");
  }
  pthread_mutex_unlock(&refilling);
  pool->next = 0;
  pool->count = pool->wanted;
}

static __attribute__((noinline)) void *nextList(Pool *pool, size_t granules) {
  if (pool->next == pool->count) fillPool(pool, granules);
  void *list = pool->lists[pool->next];
  pool->lists[pool->next++] = NULL;
  return list;
}

static void *alloc(size_t n) {
  size_t granules = n / GRANULE + 1;
  if (granules < POOLS) {
    Pool *pool = &me->pools[granules];
    void *p = pool->free ? pool->free : nextList(pool, granules);
    pool->free = GC_NEXT(p);
    GC_NEXT(p) = NULL;
    return p;
  }
  void *p = GC_MALLOC(n);
  if (!p) forg_panic("out of memory");
  return p;
}

static void *allocAtomic(size_t n) {
  if (n / GRANULE + 1 < POOLS && severalRunners()) return alloc(n);
  void *p = GC_MALLOC_ATOMIC(n);
  if (!p) forg_panic("out of memory");
  memset(p, 0, n);
  return p;
}

V forg_alloc_closure(V code, int64_t count) {
  Closure *c = alloc(sizeof(Closure) + sizeof(V) * (size_t)count);
  c->kind = K_CLOSURE;
  c->count = (int32_t)count;
  c->code = code;
  return c;
}

V forg_alloc_thunk(V code, int64_t count) {
  Thunk *t = alloc(sizeof(Thunk) + sizeof(V) * (size_t)count);
  t->kind = K_THUNK;
  t->code = code;
  t->count = count;
  return t;
}

V forg_alloc_data(int32_t tag, V name, V names, int64_t count) {
  Data *d = alloc(sizeof(Data) + sizeof(V) * (size_t)count);
  d->kind = K_DATA;
  d->tag = tag;
  d->name = name;
  d->names = names;
  d->count = count;
  return d;
}

static V cclosure(V (*fn)(V self, V x), int count) {
  Closure *c = forg_alloc_closure((V)forg_ccode, count + 1);
  c->env[0] = (V)fn;
  return c;
}

static V cthunk(V (*fn)(V self), int count) {
  Thunk *t = forg_alloc_thunk((V)forg_cthunk, count + 1);
  t->env[0] = (V)fn;
  return t;
}

enum { DEEP_LIMIT = 10000, CATCH_DEPTH = DEEP_LIMIT - DEEP_LIMIT / 10, MOST_STOPS = 4, MOST_WAITING = 100000 };

enum ThunkState { PENDING = 0, DONE = 2 };

static int32_t stateOf(Thunk *t) { return __atomic_load_n(&t->state, __ATOMIC_ACQUIRE); }
static void setState(Thunk *t, int32_t state) { __atomic_store_n(&t->state, state, __ATOMIC_RELEASE); }

static int claim(Thunk *t) {
  int32_t pending = PENDING;
  return __atomic_compare_exchange_n(&t->state, &pending, -me->id, 0, __ATOMIC_ACQUIRE, __ATOMIC_ACQUIRE);
}

static void markBusy(Thunk *t) {
  if (me->busyCount == me->busyCapacity) {
    me->busyCapacity = me->busyCapacity == 0 ? 1024 : me->busyCapacity * 2;
    Thunk **grown = GC_MALLOC(sizeof(Thunk *) * (size_t)me->busyCapacity);
    if (!grown) forg_panic("out of memory");
    if (me->busyCount > 0) memcpy(grown, me->busy, sizeof(Thunk *) * (size_t)me->busyCount);
    me->busy = grown;
  }
  me->busy[me->busyCount++] = t;
}

static V settle(V r) {
  while (!IS_IMM(r) && ((Head *)r)->kind == K_THUNK) {
    Thunk *u = r;
    if (stateOf(u) == DONE) r = u->value;
    else break;
  }
  return !IS_IMM(r) && ((Head *)r)->kind == K_THUNK ? forg_force(r) : r;
}

static void beginBlocking(void);
static void endBlocking(void);

static pthread_mutex_t awaiting = PTHREAD_MUTEX_INITIALIZER;

static __attribute__((noreturn)) void dependsOnItself(void) {
  forg_panic("This value depends on itself (an infinite loop).");
}

static void setAwaited(Thunk *t) {
  pthread_mutex_lock(&awaiting);
  me->awaited = t;
  while (t) {
    int32_t state = stateOf(t);
    if (state >= 0) break;
    if (state == -me->id) dependsOnItself();
    t = runners[-state]->awaited;
  }
  pthread_mutex_unlock(&awaiting);
}

static int heldByOther(Thunk *t) {
  int32_t state = stateOf(t);
  return state < 0 && state != -me->id;
}

static void pauseFor(int64_t nanoseconds) {
  struct timespec t = { 0, nanoseconds };
  nanosleep(&t, NULL);
}

static __attribute__((noinline)) void awaitThunk(Thunk *t) {
  for (int i = 0; i < 2000; i++) {
    if (!heldByOther(t)) return;
#if defined(__x86_64__) || defined(__i386__)
    __builtin_ia32_pause();
#endif
  }
  setAwaited(t);
  beginBlocking();
  for (int64_t pause = 20000; heldByOther(t); pause = pause < 500000 ? pause * 2 : 1000000) pauseFor(pause);
  endBlocking();
  setAwaited(NULL);
}

static V run(Thunk *t) {
  do {
    if (stateOf(t) == DONE) return t->value;
    if (!me->restartsOff && me->forceDepth >= DEEP_LIMIT && me->effects == me->effectsAtAttempt && me->catcher != NULL) {
      me->deepThunk = t;
      longjmp(*me->catcher, 1);
    }
    if (stateOf(t) == -me->id) dependsOnItself();
    if (heldByOther(t)) awaitThunk(t);
  } while (!claim(t));
  markBusy(t);
  me->forceDepth++;
  V r = settle(forg_enter(t));
  me->forceDepth--;
  me->busyCount--;
  t->value = r;
  t->code = NULL;
  for (int64_t i = 0; i < t->count; i++) t->env[i] = NULL;
  setState(t, DONE);
  return r;
}

static V runWithoutRestarts(Thunk *t) {
  me->restartsOff++;
  V r = run(t);
  me->restartsOff--;
  return r;
}

typedef struct { Thunk *thunk; int64_t stops; } Waiting;

static V catching(Thunk *first) {
  jmp_buf here;
  jmp_buf *outer = me->catcher;
  int64_t outerAttempt = me->effectsAtAttempt;
  int64_t base = me->busyCount;
  int64_t depth = me->forceDepth;
  Thunk *volatile target = first;
  volatile int64_t stops = 0;
  Waiting *volatile waiting = NULL;
  volatile int64_t count = 0;
  volatile int64_t capacity = 0;
  while (1) {
    V value;
    me->effectsAtAttempt = me->effects;
    me->catcher = &here;
    if (setjmp(here) == 0) {
      value = run(target);
    } else {
      for (int64_t i = base; i < me->busyCount; i++) setState(me->busy[i], PENDING);
      me->busyCount = base;
      me->forceDepth = depth;
      me->catcher = outer;
      me->effectsAtAttempt = outerAttempt;
      Thunk *deeper = me->deepThunk;
      stops = stops + 1;
      if (stops <= MOST_STOPS) {
        if (count == capacity) {
          if (count >= MOST_WAITING) forg_panic("This value is nested too deeply to compute (probably an infinite loop).");
          capacity = capacity == 0 ? 16 : capacity * 2;
          Waiting *grown = GC_MALLOC(sizeof(Waiting) * (size_t)capacity);
          if (count > 0) memcpy(grown, waiting, sizeof(Waiting) * (size_t)count);
          waiting = grown;
        }
        waiting[count].thunk = target;
        waiting[count].stops = stops;
        count = count + 1;
        target = deeper;
        stops = 0;
        continue;
      }
      value = runWithoutRestarts(target);
    }
    if (count == 0) {
      me->catcher = outer;
      me->effectsAtAttempt = outerAttempt;
      return value;
    }
    count = count - 1;
    target = waiting[count].thunk;
    stops = waiting[count].stops;
  }
}

V forg_force(V v) {
  while (!IS_IMM(v) && ((Head *)v)->kind == K_THUNK) {
    Thunk *t = v;
    v = stateOf(t) == DONE ? t->value : me->forceDepth == 0 || me->forceDepth == CATCH_DEPTH ? catching(t) : run(t);
  }
  return v;
}

static V evaluated(V value) {
  Thunk *t = forg_alloc_thunk(NULL, 0);
  t->state = 2;
  t->value = value;
  return t;
}

static int64_t utf8Count(const char *s, int64_t len) {
  int64_t n = 0;
  for (int64_t i = 0; i < len; i++)
    if ((s[i] & 0xC0) != 0x80) n++;
  return n;
}

static Str *newStr(int64_t len) {
  Str *s = allocAtomic(sizeof(Str) + (size_t)len + 1);
  s->kind = K_STR;
  s->cps = -1;
  s->len = len;
  return s;
}

static Str *strN(const char *bytes, int64_t len) {
  Str *s = newStr(len);
  memcpy(s->bytes, bytes, (size_t)len);
  return s;
}

static Str *strC(const char *text) { return strN(text, (int64_t)strlen(text)); }

static int64_t cpsOf(Str *s) {
  if (s->cps < 0) s->cps = (int32_t)utf8Count(s->bytes, s->len);
  return s->cps;
}

static Str *strOf(V v) {
  v = forg_force(v);
  if (KIND(v) != K_STR) forg_panic("Internal error: expected a string.");
  return v;
}

typedef struct { char *data; int64_t len, cap; } Buf;

static void bufAdd(Buf *b, const char *s, int64_t n) {
  if (b->len + n + 1 > b->cap) {
    int64_t cap = b->cap < 64 ? 64 : b->cap;
    while (cap < b->len + n + 1) cap *= 2;
    char *d = allocAtomic((size_t)cap);
    if (b->len) memcpy(d, b->data, (size_t)b->len);
    b->data = d;
    b->cap = cap;
  }
  memcpy(b->data + b->len, s, (size_t)n);
  b->len += n;
}

static void bufStr(Buf *b, Str *s) { bufAdd(b, s->bytes, s->len); }
static void bufC(Buf *b, const char *s) { bufAdd(b, s, (int64_t)strlen(s)); }
static Str *bufDone(Buf *b) { return strN(b->data ? b->data : "", b->len); }

static void encodeUtf8(Buf *b, int64_t cp) {
  char out[4];
  int n;
  if (cp < 0x80) { out[0] = (char)cp; n = 1; }
  else if (cp < 0x800) { out[0] = (char)(0xC0 | (cp >> 6)); out[1] = (char)(0x80 | (cp & 0x3F)); n = 2; }
  else if (cp < 0x10000) { out[0] = (char)(0xE0 | (cp >> 12)); out[1] = (char)(0x80 | ((cp >> 6) & 0x3F)); out[2] = (char)(0x80 | (cp & 0x3F)); n = 3; }
  else { out[0] = (char)(0xF0 | (cp >> 18)); out[1] = (char)(0x80 | ((cp >> 12) & 0x3F)); out[2] = (char)(0x80 | ((cp >> 6) & 0x3F)); out[3] = (char)(0x80 | (cp & 0x3F)); n = 4; }
  bufAdd(b, out, n);
}

static int64_t decodeUtf8(const char *s, int64_t len, int64_t *i) {
  unsigned char c = (unsigned char)s[*i];
  int64_t cp;
  int n;
  if (c < 0x80) { cp = c; n = 1; }
  else if ((c & 0xE0) == 0xC0) { cp = c & 0x1F; n = 2; }
  else if ((c & 0xF0) == 0xE0) { cp = c & 0x0F; n = 3; }
  else { cp = c & 0x07; n = 4; }
  for (int k = 1; k < n && *i + k < len; k++) cp = (cp << 6) | ((unsigned char)s[*i + k] & 0x3F);
  *i += n;
  return cp;
}

static Str *showStrings[2];
static Str *nameNil, *nameCons, *nameJust, *nameNothing, *nameOk, *nameErr, *nameEntry;
static Env *entryNames;
static Data *nilValue, *nothingValue;

static V mkData0(int32_t tag, Str *name) { return forg_alloc_data(tag, name, NULL, 0); }

static V mkData1(int32_t tag, Str *name, V a) {
  Data *d = forg_alloc_data(tag, name, NULL, 1);
  d->fields[0] = a;
  return d;
}

static V cons(V head, V tail) {
  Data *d = forg_alloc_data(1, nameCons, NULL, 2);
  d->fields[0] = head;
  d->fields[1] = tail;
  return d;
}

static V just(V a) { return mkData1(0, nameJust, a); }
static V ok(V a) { return mkData1(0, nameOk, a); }
static V err(V a) { return mkData1(1, nameErr, a); }
static V errC(const char *m) { return err(strC(m)); }

static Data *dataOf(V v) {
  v = forg_force(v);
  if (KIND(v) != K_DATA) forg_panic("Internal error: expected data.");
  return v;
}

static int isTrue(V v) { return forg_force(v) == FORG_TRUE; }

static void *gmpAlloc(size_t n) { return allocAtomic(n); }
static void *gmpRealloc(void *p, size_t old, size_t n) {
  void *q = allocAtomic(n);
  memcpy(q, p, old < n ? old : n);
  return q;
}
static void gmpFree(void *p, size_t n) { (void)p; (void)n; }

static Big *newBig(void) {
  Big *b = alloc(sizeof(Big));
  b->kind = K_BIG;
  mpz_init(b->value);
  return b;
}

static V normalize(Big *b) {
  if (mpz_fits_slong_p(b->value)) {
    long v = mpz_get_si(b->value);
    if (v >= SMALL_MIN && v <= SMALL_MAX) return MK_INT(v);
  }
  return b;
}

static void toMpz(mpz_t out, V v) {
  if (IS_INT(v)) mpz_set_si(out, INT_OF(v));
  else mpz_set(out, ((Big *)v)->value);
}

static V intOfI64(int64_t v) {
  if (v >= SMALL_MIN && v <= SMALL_MAX) return MK_INT(v);
  Big *b = newBig();
  mpz_set_si(b->value, v);
  return b;
}

V forg_big_lit(const char *digits) {
  Big *b = newBig();
  mpz_set_str(b->value, digits, 10);
  return normalize(b);
}

static int isIntValue(V v) { return IS_INT(v) || KIND(v) == K_BIG; }

static int64_t smallOf(V v) {
  v = forg_force(v);
  if (IS_INT(v)) return INT_OF(v);
  if (KIND(v) == K_BIG) return mpz_get_si(((Big *)v)->value);
  forg_panic("Internal error: expected an integer.");
}

static double floatOf(V v) {
  v = forg_force(v);
  if (KIND(v) != K_FLOAT) forg_panic("Internal error: expected a float.");
  return ((Float *)v)->value;
}

static V mkFloat(double d) {
  Float *f = allocAtomic(sizeof(Float));
  f->kind = K_FLOAT;
  f->value = d;
  return f;
}

__attribute__((noreturn)) static void bad(const char *op) {
  char m[160];
  snprintf(m, sizeof m, "Internal error: `%s` got values of unexpected types.", op);
  forg_panic(m);
}

typedef void (*MpzOp)(mpz_ptr, mpz_srcptr, mpz_srcptr);

static V bigOp(MpzOp op, V x, V y) {
  Big *r = newBig();
  mpz_t a, b;
  mpz_init(a);
  mpz_init(b);
  toMpz(a, x);
  toMpz(b, y);
  op(r->value, a, b);
  return normalize(r);
}

V forg_int64(int64_t v) { return intOfI64(v); }

typedef struct { int64_t small; V big; } Number;

Number forg_unboxed_large(V v) {
  Number n = { 0, v };
  if (IS_INT(v)) return (Number){ INT_OF(v), NULL };
  if (KIND(v) == K_BIG && mpz_fits_slong_p(((Big *)v)->value)) return (Number){ mpz_get_si(((Big *)v)->value), NULL };
  return n;
}

V forg_add(V a, V b) {
  V x = forg_force(a), y = forg_force(b);
  if (IS_INT(x) && IS_INT(y)) return intOfI64(INT_OF(x) + INT_OF(y));
  if (isIntValue(x) && isIntValue(y)) return bigOp(mpz_add, x, y);
  if (KIND(x) == K_FLOAT && KIND(y) == K_FLOAT) return mkFloat(((Float *)x)->value + ((Float *)y)->value);
  bad("+");
}

V forg_sub(V a, V b) {
  V x = forg_force(a), y = forg_force(b);
  if (IS_INT(x) && IS_INT(y)) return intOfI64(INT_OF(x) - INT_OF(y));
  if (isIntValue(x) && isIntValue(y)) return bigOp(mpz_sub, x, y);
  if (KIND(x) == K_FLOAT && KIND(y) == K_FLOAT) return mkFloat(((Float *)x)->value - ((Float *)y)->value);
  bad("-");
}

V forg_mul(V a, V b) {
  V x = forg_force(a), y = forg_force(b);
  if (IS_INT(x) && IS_INT(y)) {
    int64_t r;
    if (!__builtin_mul_overflow(INT_OF(x), INT_OF(y), &r)) return intOfI64(r);
    return bigOp(mpz_mul, x, y);
  }
  if (isIntValue(x) && isIntValue(y)) return bigOp(mpz_mul, x, y);
  if (KIND(x) == K_FLOAT && KIND(y) == K_FLOAT) return mkFloat(((Float *)x)->value * ((Float *)y)->value);
  bad("*");
}

static int isZeroInt(V v) { return IS_INT(v) ? INT_OF(v) == 0 : mpz_sgn(((Big *)v)->value) == 0; }

V forg_div(V a, V b) {
  V x = forg_force(a), y = forg_force(b);
  if (isIntValue(x) && isIntValue(y)) {
    if (isZeroInt(y)) return errC("division by zero");
    if (IS_INT(x) && IS_INT(y)) return ok(intOfI64(INT_OF(x) / INT_OF(y)));
    return ok(bigOp(mpz_tdiv_q, x, y));
  }
  if (KIND(x) == K_FLOAT && KIND(y) == K_FLOAT) {
    double d = ((Float *)y)->value;
    if (d == 0.0) return errC("division by zero");
    return ok(mkFloat(((Float *)x)->value / d));
  }
  bad("/");
}

V forg_mod(V a, V b) {
  V x = forg_force(a), y = forg_force(b);
  if (isIntValue(x) && isIntValue(y)) {
    if (isZeroInt(y)) return errC("division by zero");
    if (IS_INT(x) && IS_INT(y)) return ok(intOfI64(INT_OF(x) % INT_OF(y)));
    return ok(bigOp(mpz_tdiv_r, x, y));
  }
  if (KIND(x) == K_FLOAT && KIND(y) == K_FLOAT) {
    double d = ((Float *)y)->value;
    if (d == 0.0) return errC("division by zero");
    return ok(mkFloat(fmod(((Float *)x)->value, d)));
  }
  bad("%");
}

V forg_b_negate(V a) {
  V x = forg_force(a);
  if (IS_INT(x)) return intOfI64(-INT_OF(x));
  if (KIND(x) == K_BIG) {
    Big *r = newBig();
    mpz_neg(r->value, ((Big *)x)->value);
    return normalize(r);
  }
  if (KIND(x) == K_FLOAT) return mkFloat(-((Float *)x)->value);
  bad("negate");
}

static Str *showFloatStr(double d) {
  if (isnan(d)) return strC("NaN");
  if (isinf(d)) return strC(d > 0 ? "Infinity" : "-Infinity");
  if (d == 0.0) return strC(signbit(d) ? "-0.0" : "0.0");
  char digits[40];
  int exponent = 0, count = 0;
  for (int p = 1; p <= 17; p++) {
    char buf[64];
    snprintf(buf, sizeof buf, "%.*e", p - 1, fabs(d));
    if (strtod(buf, NULL) == fabs(d) || p == 17) {
      char *e = strchr(buf, 'e');
      exponent = atoi(e + 1);
      count = 0;
      for (char *c = buf; c < e; c++)
        if (*c >= '0' && *c <= '9') digits[count++] = *c;
      break;
    }
  }
  while (count > 1 && digits[count - 1] == '0') count--;
  Buf b = {0};
  if (d < 0) bufC(&b, "-");
  if (exponent > -5 && exponent < 17) {
    if (exponent < 0) {
      bufC(&b, "0.");
      for (int i = 0; i < -exponent - 1; i++) bufC(&b, "0");
      bufAdd(&b, digits, count);
    } else {
      for (int i = 0; i <= exponent; i++) bufAdd(&b, i < count ? &digits[i] : "0", 1);
      bufC(&b, ".");
      if (count > exponent + 1) bufAdd(&b, digits + exponent + 1, count - exponent - 1);
      else bufC(&b, "0");
    }
  } else {
    bufAdd(&b, digits, 1);
    if (count > 1) {
      bufC(&b, ".");
      bufAdd(&b, digits + 1, count - 1);
    }
    char e[16];
    snprintf(e, sizeof e, "E%c%02d", exponent < 0 ? '-' : '+', abs(exponent));
    bufC(&b, e);
  }
  return bufDone(&b);
}

static Str *showIntStr(V v) {
  if (IS_INT(v)) {
    char buf[32];
    snprintf(buf, sizeof buf, "%lld", (long long)INT_OF(v));
    return strC(buf);
  }
  char *text = mpz_get_str(NULL, 10, ((Big *)v)->value);
  return strC(text);
}

static int isName(Str *a, const char *b) { return a->len == (int64_t)strlen(b) && memcmp(a->bytes, b, (size_t)a->len) == 0; }

enum Tree { T_NONE, T_MAP, T_SET, T_VECTOR };

static int treeKind(V x) {
  if (KIND(x) != K_DATA) return T_NONE;
  Str *n = ((Data *)x)->name;
  if (isName(n, "Map.MapEmpty") || isName(n, "Map.MapNode")) return T_MAP;
  if (isName(n, "Set.SetOf")) return T_SET;
  if (isName(n, "Vector.VecEmpty") || isName(n, "Vector.VecNode")) return T_VECTOR;
  return T_NONE;
}

typedef struct { V *items; int64_t len, cap; } Vec;

static void vecAdd(Vec *v, V x) {
  if (v->len == v->cap) {
    int64_t cap = v->cap ? v->cap * 2 : 16;
    V *items = alloc(sizeof(V) * (size_t)cap);
    if (v->len) memcpy(items, v->items, sizeof(V) * (size_t)v->len);
    v->items = items;
    v->cap = cap;
  }
  v->items[v->len++] = x;
}

static V listOfVec(Vec *v) {
  V list = nilValue;
  for (int64_t i = v->len - 1; i >= 0; i--) list = cons(v->items[i], list);
  return list;
}

static void treeWalk(V node, int keysOnly, Vec *out) {
  Data *d = dataOf(node);
  if (isName(d->name, "Map.MapNode")) {
    treeWalk(d->fields[0], keysOnly, out);
    if (keysOnly) vecAdd(out, d->fields[1]);
    else {
      Data *e = forg_alloc_data(0, nameEntry, entryNames, 2);
      e->fields[0] = d->fields[1];
      e->fields[1] = d->fields[2];
      vecAdd(out, e);
    }
    treeWalk(d->fields[3], keysOnly, out);
  } else if (isName(d->name, "Vector.VecNode")) {
    treeWalk(d->fields[0], keysOnly, out);
    vecAdd(out, d->fields[1]);
    treeWalk(d->fields[2], keysOnly, out);
  }
}

static V treeItems(V x) {
  Data *d = dataOf(x);
  Vec v = {0};
  if (isName(d->name, "Set.SetOf")) treeWalk(d->fields[0], 1, &v);
  else treeWalk(d, 0, &v);
  return listOfVec(&v);
}

static int isListName(Str *n) { return isName(n, "Nil") || isName(n, "Cons"); }

static void showInto(Buf *b, V v);

static void showList(Buf *b, V v) {
  bufC(b, "[");
  Data *d = dataOf(v);
  int first = 1;
  while (d->tag == 1) {
    if (!first) bufC(b, ", ");
    first = 0;
    showInto(b, d->fields[0]);
    d = dataOf(d->fields[1]);
  }
  bufC(b, "]");
}

static int needsParens(V f) {
  V x = forg_force(f);
  if (treeKind(x) != T_NONE || KIND(x) == K_BYTES) return 1;
  if (KIND(x) == K_DATA) {
    Data *d = x;
    return d->count > 0 && d->names == NULL && !isListName(d->name);
  }
  if (IS_INT(x)) return INT_OF(x) < 0;
  if (KIND(x) == K_BIG) return mpz_sgn(((Big *)x)->value) < 0;
  if (KIND(x) == K_FLOAT) return ((Float *)x)->value < 0;
  return 0;
}

static void showInto(Buf *b, V v) {
  V x = forg_force(v);
  if (IS_INT(x) || KIND(x) == K_BIG) { bufStr(b, showIntStr(x)); return; }
  if (IS_BOOL(x)) { bufC(b, x == FORG_TRUE ? "True" : "False"); return; }
  switch (KIND(x)) {
    case K_STR: {
      Str *s = x;
      bufC(b, "\"");
      for (int64_t i = 0; i < s->len; i++) {
        char c = s->bytes[i];
        if (c == '\\') bufC(b, "\\\\");
        else if (c == '"') bufC(b, "\\\"");
        else bufAdd(b, &c, 1);
      }
      bufC(b, "\"");
      return;
    }
    case K_FLOAT: bufStr(b, showFloatStr(((Float *)x)->value)); return;
    case K_BYTES: {
      Bytes *by = x;
      bufC(b, "Bytes.fromList [");
      for (int64_t i = 0; i < by->length; i++) {
        char n[8];
        snprintf(n, sizeof n, i ? ", %u" : "%u", by->data[i]);
        bufC(b, n);
      }
      bufC(b, "]");
      return;
    }
    case K_DATA: {
      Data *d = x;
      if (isListName(d->name)) { showList(b, d); return; }
      int tree = treeKind(d);
      if (tree != T_NONE) {
        bufC(b, tree == T_MAP ? "Map.fromList " : tree == T_SET ? "Set.fromList " : "Vector.fromList ");
        showInto(b, treeItems(d));
        return;
      }
      if (d->names) {
        bufC(b, "{ ");
        for (int64_t i = 0; i < d->count; i++) {
          if (i) bufC(b, ", ");
          bufStr(b, d->names->items[i]);
          bufC(b, " = ");
          showInto(b, d->fields[i]);
        }
        bufC(b, " }");
        return;
      }
      bufStr(b, d->name);
      for (int64_t i = 0; i < d->count; i++) {
        bufC(b, " ");
        int p = needsParens(d->fields[i]);
        if (p) bufC(b, "(");
        showInto(b, d->fields[i]);
        if (p) bufC(b, ")");
      }
      return;
    }
    case K_CLOSURE: bufC(b, "<function>"); return;
    case K_WORLD: bufC(b, "<world>"); return;
    default: bufC(b, "?"); return;
  }
}

static Str *showStr(V v) {
  Buf b = {0};
  showInto(&b, v);
  return bufDone(&b);
}

V forg_b_show(V v) { return showStr(v); }

V forg_show_interp(V v) {
  V x = forg_force(v);
  if (KIND(x) == K_STR) return x;
  return showStr(x);
}

V forg_concat2(V a, V b) {
  Str *x = strOf(a), *y = strOf(b);
  Str *r = newStr(x->len + y->len);
  memcpy(r->bytes, x->bytes, (size_t)x->len);
  memcpy(r->bytes + x->len, y->bytes, (size_t)y->len);
  return r;
}

static int compareStr(Str *s, Str *t) {
  int64_t n = s->len < t->len ? s->len : t->len;
  int c = memcmp(s->bytes, t->bytes, (size_t)n);
  if (c) return c < 0 ? -1 : 1;
  return s->len < t->len ? -1 : s->len > t->len ? 1 : 0;
}

static int equalValues(V a, V b);

static int equalValues(V a, V b) {
  V x = forg_force(a), y = forg_force(b);
  if (x == y) return 1;
  if (IS_INT(x) || IS_INT(y)) return 0;
  if (IS_BOOL(x) || IS_BOOL(y)) return 0;
  uint32_t k = KIND(x);
  if (k != KIND(y)) return 0;
  switch (k) {
    case K_BIG: return mpz_cmp(((Big *)x)->value, ((Big *)y)->value) == 0;
    case K_FLOAT: return ((Float *)x)->value == ((Float *)y)->value;
    case K_STR: return compareStr(x, y) == 0;
    case K_BYTES: {
      Bytes *p = x, *q = y;
      return p->length == q->length && memcmp(p->data, q->data, (size_t)p->length) == 0;
    }
    case K_DATA: {
      if (treeKind(x) != T_NONE) return equalValues(treeItems(x), treeItems(y));
      Data *dx = x, *dy = y;
      if (dx->tag != dy->tag || dx->count != dy->count || compareStr(dx->name, dy->name) != 0) return 0;
      for (int64_t i = 0; i < dx->count; i++)
        if (!equalValues(dx->fields[i], dy->fields[i])) return 0;
      return 1;
    }
    case K_CLOSURE: forg_panic("Functions cannot be compared.");
    default: return 0;
  }
}

static int compareValues(V a, V b) {
  V x = forg_force(a), y = forg_force(b);
  if (IS_INT(x) && IS_INT(y)) return INT_OF(x) < INT_OF(y) ? -1 : INT_OF(x) > INT_OF(y) ? 1 : 0;
  if (isIntValue(x) && isIntValue(y)) {
    mpz_t p, q;
    mpz_init(p);
    mpz_init(q);
    toMpz(p, x);
    toMpz(q, y);
    int c = mpz_cmp(p, q);
    return c < 0 ? -1 : c > 0 ? 1 : 0;
  }
  if (IS_BOOL(x) && IS_BOOL(y)) return x == y ? 0 : x == FORG_FALSE ? -1 : 1;
  uint32_t k = KIND(x);
  if (k == K_FLOAT && KIND(y) == K_FLOAT) {
    double d = ((Float *)x)->value, e = ((Float *)y)->value;
    if (d < e) return -1;
    if (d > e) return 1;
    if (d == e) return 0;
    if (isnan(d)) return isnan(e) ? 0 : -1;
    return 1;
  }
  if (k == K_STR && KIND(y) == K_STR) return compareStr(x, y);
  if (k == K_BYTES && KIND(y) == K_BYTES) {
    Bytes *p = x, *q = y;
    int64_t n = p->length < q->length ? p->length : q->length;
    for (int64_t i = 0; i < n; i++)
      if (p->data[i] != q->data[i]) return p->data[i] < q->data[i] ? -1 : 1;
    return p->length < q->length ? -1 : p->length > q->length ? 1 : 0;
  }
  if (k == K_DATA && KIND(y) == K_DATA) {
    if (treeKind(x) != T_NONE) return compareValues(treeItems(x), treeItems(y));
    Data *dx = x, *dy = y;
    if (dx->tag != dy->tag) return dx->tag < dy->tag ? -1 : 1;
    int64_t n = dx->count < dy->count ? dx->count : dy->count;
    for (int64_t i = 0; i < n; i++) {
      int c = compareValues(dx->fields[i], dy->fields[i]);
      if (c) return c;
    }
    return 0;
  }
  if (k == K_CLOSURE) forg_panic("Functions cannot be compared.");
  bad("compare");
}

int32_t forg_equal(V a, V b) { return equalValues(a, b); }
int32_t forg_compare(V a, V b) { return compareValues(a, b); }
V forg_eq(V a, V b) { return boolOf(equalValues(a, b)); }
V forg_neq(V a, V b) { return boolOf(!equalValues(a, b)); }
V forg_lt(V a, V b) { return boolOf(compareValues(a, b) < 0); }
V forg_le(V a, V b) { return boolOf(compareValues(a, b) <= 0); }
V forg_gt(V a, V b) { return boolOf(compareValues(a, b) > 0); }
V forg_ge(V a, V b) { return boolOf(compareValues(a, b) >= 0); }
V forg_b_compare(V a, V b) { return MK_INT(compareValues(a, b)); }
int32_t forg_is_true(V v) { return isTrue(v); }

#define FEWEST_COPIED 4
#define MOST_COPIED 32

V forg_evaluated(V v);
static V appendCode(V self);

static V appendLater(V xs, V ys, int64_t atOnce) {
  Thunk *rest = cthunk(appendCode, 3);
  rest->env[1] = xs;
  rest->env[2] = ys;
  rest->env[3] = MK_INT(atOnce);
  return rest;
}

static V appendList(Data *xs, V ys, int64_t atOnce) {
  if (xs->tag == 0) return forg_force(ys);
  Data *first = cons(xs->fields[0], ys);
  Data *last = first;
  for (int64_t copied = 1; copied < atOnce; copied++) {
    Data *rest = forg_evaluated(xs->fields[1]);
    if (rest == NULL) break;
    if (rest->tag == 0) return first;
    Data *next = cons(rest->fields[0], ys);
    last->fields[1] = next;
    last = next;
    xs = rest;
  }
  last->fields[1] = appendLater(xs->fields[1], ys, 2 * atOnce < MOST_COPIED ? 2 * atOnce : MOST_COPIED);
  return first;
}

static V appendCode(V self) {
  Thunk *t = self;
  return appendList(dataOf(t->env[1]), t->env[2], INT_OF(t->env[3]));
}

V forg_append(V a, V b) {
  V x = forg_force(a);
  if (KIND(x) == K_STR) return forg_concat2(x, b);
  return appendList(x, b, FEWEST_COPIED);
}

V forg_field(V record, int64_t index) { return dataOf(record)->fields[index]; }

static V doneValue(V v) {
  if (v != NULL && KIND(v) == K_THUNK && stateOf(v) == DONE) return ((Thunk *)v)->value;
  return v;
}

V forg_settled(V v) {
  v = doneValue(v);
  if (v == NULL) return NULL;
  if (IS_INT(v) || IS_BOOL(v)) return v;
  uint32_t k = KIND(v);
  return k == K_STR || k == K_FLOAT || k == K_BIG ? v : NULL;
}

V forg_evaluated(V v) {
  v = doneValue(v);
  if (v == NULL || IS_INT(v) || IS_BOOL(v)) return v;
  return KIND(v) == K_THUNK ? NULL : v;
}

V forg_field_if_ready(V record, int64_t index) {
  V r = doneValue(record);
  return r != NULL && KIND(r) == K_DATA ? ((Data *)r)->fields[index] : NULL;
}

V forg_update(V record, int64_t index, V value) {
  Data *d = dataOf(record);
  Data *c = forg_alloc_data(d->tag, d->name, d->names, d->count);
  memcpy(c->fields, d->fields, sizeof(V) * (size_t)d->count);
  c->fields[index] = value;
  return c;
}

static int32_t epoch;
static int64_t callCount, nodeCount;
static Queue ready, lineWaiters;
static NodeList *sleeps;
static pthread_mutex_t graph = PTHREAD_MUTEX_INITIALIZER;
static pthread_mutex_t input = PTHREAD_MUTEX_INITIALIZER;
static pthread_cond_t workReady = PTHREAD_COND_INITIALIZER;
static pthread_cond_t workArrived = PTHREAD_COND_INITIALIZER;
static int32_t activeRunners, runningNodes, idleRunners, mostActive = 1;
static int polling, waking, finished, watcherStarted, watcherResting;
static int pollWakeup = -1;
static Node *programEnd;
static int graphOn;
static NodeList *graphNodes;

void forg_enable_graph(void) { graphOn = 1; }

enum NodeKind { NK_JOIN, NK_CONT, NK_BUILD, NK_CALL, NK_SLEEP = 5, NK_READLINE, NK_CANCEL, NK_TIMEOUT, NK_TIMER, NK_REF, NK_CLEANUP };

static NodeList *nodeCons(Node *n, NodeList *rest) {
  NodeList *l = alloc(sizeof(NodeList));
  l->node = n;
  l->next = rest;
  return l;
}

static Node *newNode(int32_t kind, V *args) {
  Node *n = alloc(sizeof(Node));
  n->kind = K_NODE;
  n->nodeKind = kind;
  n->args = args;
  n->id = ++nodeCount;
  me->effects++;
  if (graphOn) graphNodes = nodeCons(n, graphNodes);
  return n;
}

static Node *labelled(Node *n, const char *label, CallInfo *call) {
  n->label = label;
  n->graphCall = call;
  return n;
}

static V *args1(V a) {
  V *r = alloc(sizeof(V));
  r[0] = a;
  return r;
}

static V *args2(V a, V b) {
  V *r = alloc(sizeof(V) * 2);
  r[0] = a;
  r[1] = b;
  return r;
}

static void lockGraph(void) { pthread_mutex_lock(&graph); }
static void unlockGraph(void) { pthread_mutex_unlock(&graph); }

static void pushQueue(Queue *q, Node *n) {
  NodeList *l = nodeCons(n, NULL);
  if (q->tail) q->tail->next = l;
  else q->head = l;
  q->tail = l;
}

static Node *popQueue(Queue *q) {
  NodeList *l = q->head;
  if (!l) return NULL;
  q->head = l->next;
  if (!q->head) q->tail = NULL;
  return l->node;
}

static void enqueue(Node *n) { pushQueue(&ready, n); }

static void wakePoller(void) {
  uint64_t one = 1;
  if (polling && write(pollWakeup, &one, sizeof one) < 0) return;
}

static void *runRunner(void *id);

static int startThread(void *(*work)(void *), void *arg, size_t stackSize) {
  pthread_attr_t attr;
  pthread_attr_init(&attr);
  pthread_attr_setstacksize(&attr, stackSize);
  pthread_attr_setdetachstate(&attr, PTHREAD_CREATE_DETACHED);
  pthread_t thread;
  int started = pthread_create(&thread, &attr, work, arg) == 0;
  pthread_attr_destroy(&attr);
  return started;
}

static const size_t runnerStack = (size_t)1 << 30;
static const size_t firstHeap = (size_t)32 << 20;

static void startRunner(void) {
  if (runnerCount >= MOST_RUNNERS) return;
  int32_t id = runnerCount + 1;
  __atomic_store_n(&runnerCount, id, __ATOMIC_RELAXED);
  if (startThread(runRunner, (void *)(intptr_t)id, runnerStack)) waking = 1;
  else __atomic_store_n(&runnerCount, id - 1, __ATOMIC_RELAXED);
}

static void callForHelp(void) {
  int unwatched = (sleeps || lineWaiters.head) && !polling;
  int unstarted = ready.head && activeRunners < mostActive;
  if (mostActive == 1 || waking || (!unwatched && !unstarted)) return;
  if (idleRunners > 0) {
    waking = 1;
    pthread_cond_signal(&workReady);
  } else if (polling) {
    waking = 1;
    wakePoller();
  } else startRunner();
}

static void beginBlocking(void) {
  lockGraph();
  activeRunners--;
  callForHelp();
  unlockGraph();
}

static void endBlocking(void) {
  lockGraph();
  activeRunners++;
  unlockGraph();
}

static void *watchQueue(void *unused) {
  (void)unused;
  NodeList *seen = NULL;
  int quiet = 0;
  lockGraph();
  for (;;) {
    if (ready.head && ready.head == seen) callForHelp();
    quiet = ready.head ? 0 : quiet + 1;
    seen = ready.head;
    if (quiet > 20) {
      watcherResting = 1;
      pthread_cond_wait(&workArrived, &graph);
      watcherResting = 0;
      quiet = 0;
      seen = ready.head;
    }
    unlockGraph();
    pauseFor(1000000);
    lockGraph();
  }
  return NULL;
}

static void unlockWatched(void) {
  if (ready.head && mostActive > 1) {
    if (watcherResting) pthread_cond_signal(&workArrived);
    else if (!watcherStarted) watcherStarted = startThread(watchQueue, NULL, 1 << 16);
  }
  unlockGraph();
}

static CallInfo *newCall(void) {
  CallInfo *c = alloc(sizeof(CallInfo));
  c->kind = K_CALL;
  c->id = ++callCount;
  return c;
}

static int callEnded(CallInfo *c) { return c->end && c->end->state >= 2; }

static void complete(Node *n, V value) {
  n->value = value;
  n->state = 2;
  NodeList *l = n->dependents;
  n->dependents = NULL;
  for (; l; l = l->next) {
    Node *d = l->node;
    d->count--;
    if (d->count == 0 && d->state == 0) enqueue(d);
  }
}

static void addDep(Node *n, Node *d) {
  if (!n || !d) return;
  if (graphOn && d->label) n->graphDeps = nodeCons(d, n->graphDeps);
  if (d->state == 2) return;
  if (d->state == 3) {
    n->state = 3;
    n->value = d->value;
    return;
  }
  n->count++;
  d->dependents = nodeCons(n, d->dependents);
}

static void arm(Node *n) {
  if (n->count == 0 && n->state == 0) {
    if (n->nodeKind == NK_JOIN) complete(n, NULL);
    else enqueue(n);
  }
}

static void release(Node *n) {
  n->count--;
  if (n->count == 0 && n->state == 0) enqueue(n);
}

static World *mkWorld(Node *barrier, NodeList *pending, CallInfo *call) {
  World *w = alloc(sizeof(World));
  w->kind = K_WORLD;
  w->barrier = barrier;
  w->pending = pending;
  w->call = call;
  return w;
}

static World *worldOf(V v) {
  v = forg_force(v);
  if (KIND(v) != K_WORLD) forg_panic("Internal error: expected a World.");
  return v;
}

static World *worldAdd(World *w, Node *n) { return mkWorld(w->barrier, nodeCons(n, w->pending), w->call); }

static World *worldBar(World *w) {
  if (!w->pending) return w;
  lockGraph();
  Node *j = labelled(newNode(NK_JOIN, NULL), "barrier", w->call);
  addDep(j, w->barrier);
  for (NodeList *l = w->pending; l; l = l->next) addDep(j, l->node);
  arm(j);
  unlockWatched();
  return mkWorld(j, NULL, w->call);
}

static World *worldMerge(World *a, World *b) {
  if (a->call != b->call)
    forg_panic("These two Worlds belong to different calls, so they cannot be merged. A World cannot be kept and used by another call.");
  lockGraph();
  epoch++;
  for (NodeList *l = a->pending; l; l = l->next) l->node->epoch = epoch;
  NodeList *pending = a->pending;
  for (NodeList *l = b->pending; l; l = l->next)
    if (l->node->epoch != epoch) {
      l->node->epoch = epoch;
      pending = nodeCons(l->node, pending);
    }
  if (a->barrier == b->barrier) {
    unlockGraph();
    return mkWorld(a->barrier, pending, a->call);
  }
  Node *j = labelled(newNode(NK_JOIN, NULL), "join", a->call);
  addDep(j, a->barrier);
  addDep(j, b->barrier);
  arm(j);
  unlockWatched();
  return mkWorld(j, pending, a->call);
}

static Node *effect(World *w, int32_t kind, V *args, Action action, const char *label) {
  if (callEnded(w->call)) forg_panic("This World belongs to a call that has ended. A World cannot be kept and used by another call.");
  Node *n = labelled(newNode(kind, args), label, w->call);
  n->action = action;
  n->call = w->call;
  addDep(n, w->barrier);
  arm(n);
  return n;
}

static V doEffect(V world, int32_t kind, V *args, Action action, const char *label) {
  World *w = worldOf(world);
  lockGraph();
  Node *n = effect(w, kind, args, action, label);
  unlockWatched();
  return worldAdd(w, n);
}

static Node *continuation(CallInfo *call) {
  Node *n = labelled(newNode(NK_CONT, NULL), "continuation", call);
  n->count = 1;
  return n;
}

static V withResult(V world, int32_t kind, V *args, Action action, V k, const char *label) {
  World *before = worldOf(world);
  lockGraph();
  Node *e = effect(before, kind, args, action, label);
  World *w = worldAdd(before, e);
  Node *barrier = continuation(w->call);
  Node *rest = continuation(w->call);
  V *env = alloc(sizeof(V) * 5);
  env[0] = k;
  env[1] = e;
  env[2] = w;
  env[3] = barrier;
  env[4] = rest;
  Node *build = labelled(newNode(NK_BUILD, env), "continuation", w->call);
  build->call = w->call;
  addDep(build, e);
  arm(build);
  unlockWatched();
  return mkWorld(barrier, nodeCons(rest, w->pending), w->call);
}

static V doCall(V world, const char *label, Action action, int n, ...) {
  V *args = alloc(sizeof(V) * (size_t)(n ? n : 1));
  va_list ap;
  va_start(ap, n);
  for (int i = 0; i < n; i++) args[i] = va_arg(ap, V);
  va_end(ap);
  return doEffect(world, NK_CALL, args, action, label);
}

static V withCall(V world, V k, const char *label, Action action, int n, ...) {
  V *args = alloc(sizeof(V) * (size_t)(n ? n : 1));
  va_list ap;
  va_start(ap, n);
  for (int i = 0; i < n; i++) args[i] = va_arg(ap, V);
  va_end(ap);
  return withResult(world, NK_CALL, args, action, k, label);
}

static World *worldFor(CallInfo *c) {
  lockGraph();
  Node *start = newNode(NK_JOIN, NULL);
  start->state = 2;
  unlockGraph();
  return mkWorld(start, NULL, c);
}

V forg_fresh_world(void) {
  lockGraph();
  CallInfo *c = newCall();
  unlockGraph();
  return worldFor(c);
}

static void startCleanup(CallInfo *c, V cleanup) {
  CallInfo *own = newCall();
  own->label = c->label;
  Node *ended = newNode(NK_CONT, NULL);
  ended->count = 1;
  own->end = ended;
  addDep(c->end, ended);
  V *args = alloc(sizeof(V) * 3);
  args[0] = cleanup;
  args[1] = own;
  args[2] = ended;
  arm(newNode(NK_CLEANUP, args));
}

static void runCleanup(Node *n) {
  World *w = worldBar(worldOf(forg_apply(n->args[0], worldFor(n->args[1]))));
  Node *ended = n->args[2];
  lockGraph();
  addDep(ended, w->barrier);
  release(ended);
  complete(n, NULL);
  unlockGraph();
}

static void callCancel(CallInfo *c) {
  if (c->cancelled || callEnded(c)) return;
  c->cancelled = 1;
  Cleanups *l = c->cleanups;
  c->cleanups = NULL;
  for (; l; l = l->next) startCleanup(c, l->cleanup);
  wakePoller();
}

static void callOnCancel(CallInfo *c, V cleanup) {
  if (callEnded(c)) return;
  if (c->cancelled) startCleanup(c, cleanup);
  else {
    Cleanups *l = alloc(sizeof(Cleanups));
    l->cleanup = cleanup;
    l->next = c->cleanups;
    c->cleanups = l;
  }
}

static int64_t now(void) {
  struct timespec t;
  clock_gettime(CLOCK_MONOTONIC, &t);
  return (int64_t)t.tv_sec * 1000000000 + t.tv_nsec;
}

static int64_t deadlineOf(Node *n) {
  if (n->call && n->call->cancelled) return 0;
  return n->deadline;
}

static void wake(Node *n) {
  if (n->nodeKind == NK_TIMER) {
    n->state = 2;
    callCancel(n->call);
  } else complete(n, NULL);
}

static char *inData;
static int64_t inLen, inPos, inCap;
static int inEof;

static int64_t lineEnd(void) {
  for (int64_t i = inPos; i < inLen; i++)
    if (inData[i] == '\n') return i;
  return -1;
}

static void fillStdin(void) {
  if (inEof) return;
  if (inCap - inLen < 65536) {
    int64_t keep = inLen - inPos;
    int64_t cap = inCap < 131072 ? 131072 : inCap;
    while (cap - keep < 65536) cap *= 2;
    char *d = allocAtomic((size_t)cap);
    if (keep) memcpy(d, inData + inPos, (size_t)keep);
    inData = d;
    inCap = cap;
    inLen = keep;
    inPos = 0;
  }
  ssize_t n = read(0, inData + inLen, (size_t)(inCap - inLen));
  if (n <= 0) inEof = 1;
  else inLen += n;
}

static V takeLine(void) {
  int64_t end = lineEnd();
  if (end < 0) {
    if (!inEof) return NULL;
    if (inPos >= inLen) return strC("");
    end = inLen;
  }
  int64_t stop = end;
  if (stop > inPos && inData[stop - 1] == '\r') stop--;
  Str *s = strN(inData + inPos, stop - inPos);
  inPos = end < inLen ? end + 1 : inLen;
  return s;
}

static V readLineBlocking(int *eof) {
  pthread_mutex_lock(&input);
  for (;;) {
    int64_t end = lineEnd();
    if (end >= 0 || inEof) {
      *eof = end < 0 && inPos >= inLen;
      V line = takeLine();
      pthread_mutex_unlock(&input);
      return line;
    }
    beginBlocking();
    fillStdin();
    endBlocking();
  }
}

static void serveStdin(void) {
  while (lineWaiters.head) {
    V line = takeLine();
    if (!line) return;
    Node *n = popQueue(&lineWaiters);
    complete(n, line);
  }
}

static int pollTimeout(void) {
  if (!sleeps) return -1;
  int64_t soonest = INT64_MAX;
  for (NodeList *l = sleeps; l; l = l->next) {
    int64_t d = deadlineOf(l->node);
    if (d < soonest) soonest = d;
  }
  int64_t wait = soonest - now();
  if (wait < 0) wait = 0;
  int64_t ms = (wait + 999999) / 1000000;
  return ms > INT32_MAX ? INT32_MAX : (int)ms;
}

static void wakeSleepers(void) {
  if (!sleeps) return;
  int64_t t = now();
  NodeList *keep = NULL;
  NodeList *l = sleeps;
  sleeps = NULL;
  for (; l; l = l->next) {
    if (deadlineOf(l->node) <= t) wake(l->node);
    else keep = nodeCons(l->node, keep);
  }
  for (NodeList *k = keep; k; k = k->next) sleeps = nodeCons(k->node, sleeps);
}

static void waitHost(void) {
  struct pollfd fds[2] = { { pollWakeup, POLLIN, 0 }, { 0, POLLIN, 0 } };
  int timeout = pollTimeout();
  int reading = lineWaiters.head != NULL;
  polling = 1;
  unlockGraph();
  poll(fds, reading ? 2 : 1, timeout);
  int readable = reading && fds[1].revents;
  if (readable) {
    pthread_mutex_lock(&input);
    if (poll(fds + 1, 1, 0) > 0) fillStdin();
  }
  lockGraph();
  polling = 0;
  waking = 0;
  uint64_t calls;
  if (fds[0].revents && read(pollWakeup, &calls, sizeof calls) < 0) calls = 0;
  wakeSleepers();
  if (readable) {
    serveStdin();
    pthread_mutex_unlock(&input);
  }
}

static void sleepUntil(Node *n, int64_t ms) {
  n->deadline = now() + ms * 1000000;
  n->state = 1;
  sleeps = nodeCons(n, sleeps);
  wakePoller();
}

static void finish(Node *n, V value) {
  lockGraph();
  complete(n, value);
  unlockGraph();
}

static int takeRef(Ref *r, Node *n) {
  lockGraph();
  if (!n->hasRef && r->taken) pushQueue(&r->waiting, n);
  else n->hasRef = r->taken = 1;
  int taken = n->hasRef;
  unlockGraph();
  return taken;
}

static void giveRef(Ref *r) {
  Node *next = popQueue(&r->waiting);
  if (!next) {
    r->taken = 0;
    return;
  }
  next->hasRef = 1;
  next->state = 0;
  enqueue(next);
}

static Ref *refOf(V v) { return (Ref *)forg_force(v); }

static void runCancelled(Node *n) {
  lockGraph();
  if (n->nodeKind == NK_BUILD) {
    release(n->args[3]);
    release(n->args[4]);
  }
  if (n->hasRef) giveRef(doneValue(n->args[0]));
  complete(n, NULL);
  unlockGraph();
}

static void runRef(Node *n) {
  Ref *r = refOf(n->args[0]);
  if (!takeRef(r, n)) return;
  V value = n->action(n->args);
  lockGraph();
  giveRef(r);
  complete(n, value);
  unlockGraph();
}

static void runReadLine(Node *n) {
  pthread_mutex_lock(&input);
  lockGraph();
  V line = lineWaiters.head ? NULL : takeLine();
  if (line) complete(n, line);
  else {
    pushQueue(&lineWaiters, n);
    wakePoller();
  }
  unlockGraph();
  pthread_mutex_unlock(&input);
}

static void runBuild(Node *n) {
  Node *e = n->args[1], *barrier = n->args[3], *rest = n->args[4];
  World *w = worldOf(forg_apply(forg_apply(n->args[0], e->value), n->args[2]));
  lockGraph();
  addDep(barrier, w->barrier);
  addDep(rest, w->barrier);
  for (NodeList *l = w->pending; l; l = l->next) addDep(rest, l->node);
  release(barrier);
  release(rest);
  complete(n, NULL);
  unlockGraph();
}

static void runSleep(Node *n) {
  int64_t ms = smallOf(n->args[0]);
  lockGraph();
  if (ms <= 0) complete(n, NULL);
  else sleepUntil(n, ms);
  unlockGraph();
}

static void runTimeout(Node *n) {
  int64_t ms = smallOf(n->args[0]);
  lockGraph();
  if (ms > 0) {
    Node *t = labelled(newNode(NK_TIMER, NULL), "timer", n->call);
    t->call = n->call;
    sleepUntil(t, ms);
  }
  complete(n, NULL);
  unlockGraph();
}

static void runCancel(Node *n) {
  CallInfo *c = forg_force(n->args[0]);
  lockGraph();
  callCancel(c);
  complete(n, NULL);
  unlockGraph();
}

static void runNode(Node *n) {
  if (n->call && __atomic_load_n(&n->call->cancelled, __ATOMIC_RELAXED)) {
    runCancelled(n);
    return;
  }
  switch (n->nodeKind) {
    case NK_CALL: finish(n, n->action(n->args)); return;
    case NK_SLEEP: runSleep(n); return;
    case NK_CANCEL: runCancel(n); return;
    case NK_TIMEOUT: runTimeout(n); return;
    case NK_READLINE: runReadLine(n); return;
    case NK_BUILD: runBuild(n); return;
    case NK_REF: runRef(n); return;
    case NK_CLEANUP: runCleanup(n); return;
    default: finish(n, NULL); return;
  }
}

static Node *nextReady(void) {
  for (Node *n = popQueue(&ready); n; n = popQueue(&ready)) {
    if (n->state != 0 || n->count > 0) continue;
    if (n->nodeKind == NK_JOIN || n->nodeKind == NK_CONT) {
      complete(n, NULL);
      continue;
    }
    n->state = 1;
    return n;
  }
  return NULL;
}

static void startWork(void) {
  runningNodes++;
  activeRunners++;
}

static void endWork(void) {
  runningNodes--;
  activeRunners--;
}

static void runUntilFinished(void) {
  while (!finished) {
    Node *n = nextReady();
    if (n) {
      startWork();
      callForHelp();
      unlockGraph();
      runNode(n);
      lockGraph();
      endWork();
    } else if (runningNodes == 0 && programEnd->state >= 2) {
      finished = 1;
      pthread_cond_broadcast(&workReady);
      wakePoller();
    } else if (__fpending(stdout) > 0) {
      unlockGraph();
      flushAll();
      lockGraph();
    } else if ((sleeps || lineWaiters.head) && !polling) {
      waitHost();
    } else {
      if (runningNodes == 0 && !polling) forg_panic("Internal error: effects are waiting for each other and can never finish.");
      idleRunners++;
      pthread_cond_wait(&workReady, &graph);
      idleRunners--;
      waking = 0;
    }
  }
}

static void *runRunner(void *id) {
  struct GC_stack_base base;
  GC_get_stack_base(&base);
  GC_register_my_thread(&base);
  becomeRunner((int32_t)(intptr_t)id);
  lockGraph();
  waking = 0;
  runUntilFinished();
  unlockGraph();
  for (;;) pause();
}

static int32_t allowedRunners(void) {
  const char *asked = getenv("FORG_THREADS");
  int count = asked ? atoi(asked) : 0;
  cpu_set_t cpus;
  if (count <= 0 && sched_getaffinity(0, sizeof cpus, &cpus) == 0) count = CPU_COUNT(&cpus);
  return count < 1 ? 1 : count > MOST_RUNNERS ? MOST_RUNNERS : count;
}

static void runProgramWorld(V (*program)(void)) {
  mostActive = allowedRunners();
  pollWakeup = eventfd(0, EFD_CLOEXEC | EFD_NONBLOCK);
  if (pollWakeup < 0) forg_panic("cannot start the scheduler");
  startWork();
  World *w = worldBar(worldOf(program()));
  lockGraph();
  programEnd = w->barrier;
  w->call->end = programEnd;
  endWork();
  runUntilFinished();
  unlockGraph();
}

static V mergeCode(V self, V w) {
  Closure *c = self;
  return worldMerge(worldOf(forg_apply(c->env[1], w)), worldOf(forg_apply(c->env[2], w)));
}

static V barrierCode(V self, V w) {
  Closure *c = self;
  return worldBar(worldOf(forg_apply(c->env[1], w)));
}

static V thenCode(V self, V w) {
  Closure *c = self;
  return forg_apply(c->env[2], worldBar(worldOf(forg_apply(c->env[1], w))));
}

V forg_merge(V a, V b) {
  V x = forg_force(a);
  if (KIND(x) == K_WORLD) return worldMerge(x, worldOf(b));
  Closure *c = cclosure(mergeCode, 2);
  c->env[1] = x;
  c->env[2] = b;
  return c;
}

V forg_barrier(V a) {
  V x = forg_force(a);
  if (KIND(x) == K_WORLD) return worldBar(x);
  Closure *c = cclosure(barrierCode, 1);
  c->env[1] = x;
  return c;
}

V forg_then(V a, V b) {
  V x = forg_force(a);
  if (KIND(x) == K_WORLD) return forg_apply(b, worldBar(x));
  Closure *c = cclosure(thenCode, 2);
  c->env[1] = x;
  c->env[2] = b;
  return c;
}

static void writeLine(FILE *f, V s) {
  Str *t = strOf(s);
  if (f == stderr) fflush(stdout);
  flockfile(f);
  fwrite(t->bytes, 1, (size_t)t->len, f);
  fputc('\n', f);
  funlockfile(f);
  if (f == stderr) fflush(stderr);
}

static V printAction(V *args) { writeLine(stdout, args[0]); return NULL; }
static V printErrorAction(V *args) { writeLine(stderr, args[0]); return NULL; }

V forg_b_Console_print(V s, V w) { return doCall(w, "Console.print", printAction, 1, s); }
V forg_b_Console_printError(V s, V w) { return doCall(w, "Console.printError", printErrorAction, 1, s); }
V forg_b_Console_readLine(V k, V w) { return withResult(w, NK_READLINE, NULL, NULL, k, "Console.readLine"); }

static V linesCode(V self) {
  (void)self;
  int eof = 0;
  V line = readLineBlocking(&eof);
  if (eof) return nilValue;
  return cons(line, cthunk(linesCode, 0));
}

static V linesAction(V *args) { (void)args; return cthunk(linesCode, 0); }

V forg_b_Console_lines(V k, V w) { return withCall(w, k, "Console.lines", linesAction, 0); }

V forg_b_Time_sleep(V ms, V w) { return doEffect(w, NK_SLEEP, args1(ms), NULL, "Time.sleep"); }

static V refNewAction(V *args) {
  Ref *r = alloc(sizeof(Ref));
  r->kind = K_REF;
  r->value = args[0];
  return r;
}

static V refReadAction(V *args) { return refOf(args[0])->value; }
static V refWriteAction(V *args) { refOf(args[0])->value = args[1]; return NULL; }
static V refModifyAction(V *args) {
  Ref *r = refOf(args[0]);
  V next = forg_force(forg_apply(args[1], r->value));
  r->value = next;
  return next;
}

V forg_b_Ref_new(V value, V k, V w) { return withCall(w, k, "Ref.new", refNewAction, 1, value); }
V forg_b_Ref_read(V r, V k, V w) { return withResult(w, NK_REF, args1(r), refReadAction, k, "Ref.read"); }
V forg_b_Ref_write(V r, V value, V w) { return doEffect(w, NK_REF, args2(r, value), refWriteAction, "Ref.write"); }
V forg_b_Ref_modify(V r, V f, V k, V w) { return withResult(w, NK_REF, args2(r, f), refModifyAction, k, "Ref.modify"); }

V forg_b_Call_current(V k, V w) {
  World *world = worldOf(w);
  return forg_apply(forg_apply(k, world->call), world);
}

V forg_b_Call_cancel(V c, V w) { return doEffect(w, NK_CANCEL, args1(c), NULL, "Call.cancel"); }
V forg_b_Call_timeout(V ms, V w) { return doEffect(w, NK_TIMEOUT, args1(ms), NULL, "Call.timeout"); }

V forg_b_Call_onCancel(V cleanup, V w) {
  World *world = worldOf(w);
  lockGraph();
  callOnCancel(world->call, cleanup);
  unlockWatched();
  return world;
}

V forg_b_Call_label(V label, V w) {
  World *world = worldOf(w);
  world->call->label = strOf(label);
  return world;
}


extern const int32_t forg_upper[], forg_lower[], forg_white[];
extern const int64_t forg_upper_count, forg_lower_count, forg_white_count;

static int64_t caseMap(const int32_t *runs, int64_t count, int64_t c) {
  int64_t lo = 0, hi = count / 4 - 1;
  while (lo <= hi) {
    int64_t mid = (lo + hi) / 2;
    const int32_t *r = runs + 4 * mid;
    if (c < r[0]) hi = mid - 1;
    else if (c > r[1]) lo = mid + 1;
    else return (c - r[0]) % r[3] == 0 ? c + r[2] : c;
  }
  return c;
}

static int isWhite(int64_t c) {
  int64_t lo = 0, hi = forg_white_count / 2 - 1;
  while (lo <= hi) {
    int64_t mid = (lo + hi) / 2;
    if (c < forg_white[2 * mid]) hi = mid - 1;
    else if (c > forg_white[2 * mid + 1]) lo = mid + 1;
    else return 1;
  }
  return 0;
}

static Str *mapCase(Str *s, const int32_t *runs, int64_t count) {
  Buf b = {0};
  int64_t i = 0;
  while (i < s->len) encodeUtf8(&b, caseMap(runs, count, decodeUtf8(s->bytes, s->len, &i)));
  return bufDone(&b);
}

static Str *trimStr(Str *s) {
  int64_t start = 0, end = s->len;
  while (start < end) {
    int64_t i = start;
    if (!isWhite(decodeUtf8(s->bytes, s->len, &i))) break;
    start = i;
  }
  while (end > start) {
    int64_t j = end - 1;
    while (j > start && (s->bytes[j] & 0xC0) == 0x80) j--;
    int64_t k = j;
    if (!isWhite(decodeUtf8(s->bytes, s->len, &k))) break;
    end = j;
  }
  return strN(s->bytes + start, end - start);
}

static int64_t byteOfCp(Str *s, int64_t cp) {
  int64_t i = 0, n = 0;
  while (i < s->len && n < cp) {
    i++;
    while (i < s->len && (s->bytes[i] & 0xC0) == 0x80) i++;
    n++;
  }
  return i;
}

static int64_t findBytes(Str *hay, Str *needle, int64_t from) {
  if (needle->len == 0) return from <= hay->len ? from : -1;
  for (int64_t i = from; i + needle->len <= hay->len; i++)
    if (memcmp(hay->bytes + i, needle->bytes, (size_t)needle->len) == 0) return i;
  return -1;
}

static int64_t clampIndex(V v, int64_t length) {
  V x = forg_force(v);
  if (KIND(x) == K_BIG) return mpz_sgn(((Big *)x)->value) < 0 ? 0 : length;
  int64_t i = INT_OF(x);
  return i < 0 ? 0 : i > length ? length : i;
}

V forg_b_String_length(V s) { return MK_INT(cpsOf(strOf(s))); }
V forg_b_String_trim(V s) { return trimStr(strOf(s)); }
V forg_b_String_toUpper(V s) { return mapCase(strOf(s), forg_upper, forg_upper_count); }
V forg_b_String_toLower(V s) { return mapCase(strOf(s), forg_lower, forg_lower_count); }

V forg_b_String_join(V sep, V xs) {
  Str *t = strOf(sep);
  Buf b = {0};
  Data *d = dataOf(xs);
  int first = 1;
  while (d->tag == 1) {
    if (!first) bufStr(&b, t);
    first = 0;
    bufStr(&b, strOf(d->fields[0]));
    d = dataOf(d->fields[1]);
  }
  return bufDone(&b);
}

V forg_b_String_split(V sep, V s) {
  Str *t = strOf(sep), *x = strOf(s);
  Vec parts = {0};
  if (t->len == 0) vecAdd(&parts, x);
  else {
    int64_t start = 0;
    for (;;) {
      int64_t i = findBytes(x, t, start);
      if (i < 0) break;
      vecAdd(&parts, strN(x->bytes + start, i - start));
      start = i + t->len;
    }
    vecAdd(&parts, strN(x->bytes + start, x->len - start));
  }
  return listOfVec(&parts);
}

static int isSpaceAscii(int c) { return c == ' ' || (c >= 9 && c <= 13); }

V forg_b_String_toInt(V s) {
  Str *t = trimStr(strOf(s));
  int64_t i = 0;
  if (i < t->len && (t->bytes[i] == '+' || t->bytes[i] == '-')) i++;
  if (i == t->len) return nothingValue;
  for (int64_t j = i; j < t->len; j++)
    if (t->bytes[j] < '0' || t->bytes[j] > '9') return nothingValue;
  const char *digits = t->bytes[0] == '+' ? t->bytes + 1 : t->bytes;
  return just(forg_big_lit(digits));
}

V forg_b_String_fromInt(V i) { return showIntStr(forg_force(i)); }

V forg_b_String_toFloat(V s) {
  Str *t = trimStr(strOf(s));
  int64_t i = 0, n = t->len;
  const char *c = t->bytes;
  if (i < n && (c[i] == '+' || c[i] == '-')) i++;
  int64_t digits = 0;
  while (i < n && c[i] >= '0' && c[i] <= '9') { i++; digits++; }
  if (!digits) return nothingValue;
  if (i < n && c[i] == '.') {
    i++;
    int64_t frac = 0;
    while (i < n && c[i] >= '0' && c[i] <= '9') { i++; frac++; }
    if (!frac) return nothingValue;
  }
  if (i < n && (c[i] == 'e' || c[i] == 'E')) {
    i++;
    if (i < n && (c[i] == '+' || c[i] == '-')) i++;
    int64_t exp = 0;
    while (i < n && c[i] >= '0' && c[i] <= '9') { i++; exp++; }
    if (!exp) return nothingValue;
  }
  if (i != n) return nothingValue;
  return just(mkFloat(strtod(c, NULL)));
}

V forg_b_String_codePoints(V s) {
  Str *t = strOf(s);
  Vec v = {0};
  int64_t i = 0;
  while (i < t->len) vecAdd(&v, MK_INT(decodeUtf8(t->bytes, t->len, &i)));
  return listOfVec(&v);
}

static void addCodePoint(Buf *b, V c) {
  V x = forg_force(c);
  int64_t cp = IS_INT(x) ? INT_OF(x) : -1;
  if (cp < 0 || cp > 0x10FFFF || (cp >= 0xD800 && cp <= 0xDFFF)) cp = 0xFFFD;
  encodeUtf8(b, cp);
}

V forg_b_String_fromCodePoints(V xs) {
  Buf b = {0};
  Data *d = dataOf(xs);
  while (d->tag == 1) {
    addCodePoint(&b, d->fields[0]);
    d = dataOf(d->fields[1]);
  }
  return bufDone(&b);
}

V forg_b_String_chars(V s) {
  Str *t = strOf(s);
  Vec v = {0};
  int64_t i = 0;
  while (i < t->len) {
    int64_t start = i;
    decodeUtf8(t->bytes, t->len, &i);
    vecAdd(&v, strN(t->bytes + start, i - start));
  }
  return listOfVec(&v);
}

V forg_b_String_slice(V start, V end, V s) {
  Str *t = strOf(s);
  int64_t length = cpsOf(t);
  int64_t from = clampIndex(start, length);
  int64_t to = clampIndex(end, length);
  if (to < from) to = from;
  int64_t a = byteOfCp(t, from), b = byteOfCp(t, to);
  return strN(t->bytes + a, b - a);
}

V forg_b_String_contains(V needle, V s) { return boolOf(findBytes(strOf(s), strOf(needle), 0) >= 0); }

V forg_b_String_startsWith(V prefix, V s) {
  Str *p = strOf(prefix), *t = strOf(s);
  return boolOf(p->len <= t->len && memcmp(t->bytes, p->bytes, (size_t)p->len) == 0);
}

V forg_b_String_endsWith(V suffix, V s) {
  Str *p = strOf(suffix), *t = strOf(s);
  return boolOf(p->len <= t->len && memcmp(t->bytes + t->len - p->len, p->bytes, (size_t)p->len) == 0);
}

V forg_b_String_indexOf(V needle, V s) {
  Str *t = strOf(s);
  int64_t i = findBytes(t, strOf(needle), 0);
  if (i < 0) return nothingValue;
  return just(MK_INT(utf8Count(t->bytes, i)));
}

V forg_b_String_replace(V old, V replacement, V s) {
  Str *o = strOf(old), *r = strOf(replacement), *t = strOf(s);
  if (o->len == 0) return t;
  Buf b = {0};
  int64_t start = 0;
  for (;;) {
    int64_t i = findBytes(t, o, start);
    if (i < 0) break;
    bufAdd(&b, t->bytes + start, i - start);
    bufStr(&b, r);
    start = i + o->len;
  }
  bufAdd(&b, t->bytes + start, t->len - start);
  return bufDone(&b);
}

V forg_b_String_repeat(V n, V s) {
  int64_t k = smallOf(n);
  Str *t = strOf(s);
  Buf b = {0};
  for (int64_t i = 0; i < k; i++) bufStr(&b, t);
  return bufDone(&b);
}

static V charTest(V c, int (*test)(int64_t)) {
  V x = forg_force(c);
  if (!IS_INT(x)) return FORG_FALSE;
  int64_t i = INT_OF(x);
  return boolOf(i >= 0 && i < 128 && test(i));
}

static int digitP(int64_t c) { return c >= '0' && c <= '9'; }
static int upperP(int64_t c) { return c >= 'A' && c <= 'Z'; }
static int lowerP(int64_t c) { return c >= 'a' && c <= 'z'; }
static int alphaP(int64_t c) { return upperP(c) || lowerP(c); }
static int alnumP(int64_t c) { return alphaP(c) || digitP(c); }
static int spaceP(int64_t c) { return isSpaceAscii((int)c); }

V forg_b_Char_isDigit(V c) { return charTest(c, digitP); }
V forg_b_Char_isAlpha(V c) { return charTest(c, alphaP); }
V forg_b_Char_isAlphaNum(V c) { return charTest(c, alnumP); }
V forg_b_Char_isSpace(V c) { return charTest(c, spaceP); }
V forg_b_Char_isUpper(V c) { return charTest(c, upperP); }
V forg_b_Char_isLower(V c) { return charTest(c, lowerP); }

V forg_b_Int_toFloat(V i) {
  V x = forg_force(i);
  if (IS_INT(x)) return mkFloat((double)INT_OF(x));
  char *text = mpz_get_str(NULL, 10, ((Big *)x)->value);
  return mkFloat(strtod(text, NULL));
}

V forg_b_Float_round(V f) {
  double d = nearbyint(floatOf(f));
  if (!isfinite(d)) forg_panic("Float.round: the value is not a finite number.");
  Big *b = newBig();
  mpz_set_d(b->value, d);
  return normalize(b);
}

V forg_b_Float_toBytes(V f) {
  double d = floatOf(f);
  uint64_t bits;
  memcpy(&bits, &d, 8);
  V list = nilValue;
  for (int i = 7; i >= 0; i--) list = cons(MK_INT((bits >> (8 * i)) & 255), list);
  return list;
}

static Bytes *bytesOf(V v) {
  v = forg_force(v);
  if (KIND(v) != K_BYTES) forg_panic("Internal error: expected bytes.");
  return v;
}

static Bytes *newBytes(int64_t n) {
  Bytes *b = allocAtomic(sizeof(Bytes) + (size_t)n);
  b->kind = K_BYTES;
  b->length = n;
  return b;
}

V forg_b_Bytes_length(V b) { return MK_INT(bytesOf(b)->length); }

V forg_b_Bytes_get(V i, V b) {
  Bytes *by = bytesOf(b);
  int64_t index = smallOf(i);
  if (index < 0 || index >= by->length) {
    char m[160];
    snprintf(m, sizeof m, "Bytes.get: the index %lld is outside the %lld bytes.", (long long)index, (long long)by->length);
    forg_panic(m);
  }
  return MK_INT(by->data[index]);
}

V forg_b_Bytes_toList(V b) {
  Bytes *by = bytesOf(b);
  V list = nilValue;
  for (int64_t i = by->length - 1; i >= 0; i--) list = cons(MK_INT(by->data[i]), list);
  return list;
}

static Bytes *byteArray(V xs) {
  Vec v = {0};
  Data *d = dataOf(xs);
  while (d->tag == 1) {
    vecAdd(&v, d->fields[0]);
    d = dataOf(d->fields[1]);
  }
  Bytes *b = newBytes(v.len);
  for (int64_t i = 0; i < v.len; i++) b->data[i] = (uint8_t)(smallOf(v.items[i]) & 0xFF);
  return b;
}

V forg_b_Bytes_fromList(V xs) { return byteArray(xs); }

V forg_b_Bytes_concat(V parts) {
  Vec v = {0};
  int64_t total = 0;
  Data *d = dataOf(parts);
  while (d->tag == 1) {
    Bytes *part = bytesOf(d->fields[0]);
    vecAdd(&v, part);
    total += part->length;
    d = dataOf(d->fields[1]);
  }
  Bytes *b = newBytes(total);
  int64_t at = 0;
  for (int64_t i = 0; i < v.len; i++) {
    Bytes *part = v.items[i];
    memcpy(b->data + at, part->data, (size_t)part->length);
    at += part->length;
  }
  return b;
}

V forg_b_List_length(V xs) {
  int64_t n = 0;
  Data *d = dataOf(xs);
  while (d->tag == 1) {
    n++;
    d = dataOf(d->fields[1]);
  }
  return MK_INT(n);
}

V forg_b_List_head(V xs) {
  Data *d = dataOf(xs);
  return d->tag == 1 ? just(d->fields[0]) : nothingValue;
}

static V applyCode(V self) {
  Thunk *t = self;
  return forg_apply(t->env[1], t->env[2]);
}

static V apply2Code(V self) {
  Thunk *t = self;
  return forg_apply(forg_apply(t->env[1], t->env[2]), t->env[3]);
}

static V mapCode(V self);

V forg_b_List_map(V f, V xs) {
  Data *d = dataOf(xs);
  if (d->tag == 0) return nilValue;
  Thunk *head = cthunk(applyCode, 2);
  head->env[1] = f;
  head->env[2] = d->fields[0];
  Thunk *tail = cthunk(mapCode, 2);
  tail->env[1] = f;
  tail->env[2] = d->fields[1];
  return cons(head, tail);
}

static V mapCode(V self) {
  Thunk *t = self;
  return forg_b_List_map(t->env[1], t->env[2]);
}

static V filterCode(V self);

V forg_b_List_filter(V p, V xs) {
  Data *d = dataOf(xs);
  while (d->tag == 1) {
    V head = d->fields[0];
    if (isTrue(forg_apply(p, head))) {
      Thunk *tail = cthunk(filterCode, 2);
      tail->env[1] = p;
      tail->env[2] = d->fields[1];
      return cons(head, tail);
    }
    d = dataOf(d->fields[1]);
  }
  return nilValue;
}

static V filterCode(V self) {
  Thunk *t = self;
  return forg_b_List_filter(t->env[1], t->env[2]);
}

V forg_b_List_foldl(V f, V acc, V xs) {
  V a = acc;
  Data *d = dataOf(xs);
  while (d->tag == 1) {
    a = forg_force(forg_apply(forg_apply(f, d->fields[0]), a));
    d = dataOf(d->fields[1]);
  }
  return a;
}

static V rangeCode(V self);

V forg_b_List_range(V from, V to) {
  V a = forg_force(from), b = forg_force(to);
  if (compareValues(a, b) > 0) return nilValue;
  Thunk *tail = cthunk(rangeCode, 2);
  tail->env[1] = a;
  tail->env[2] = b;
  return cons(a, tail);
}

static V rangeCode(V self) {
  Thunk *t = self;
  return forg_b_List_range(forg_add(t->env[1], MK_INT(1)), t->env[2]);
}

V forg_b_List_repeat(V n, V x) {
  int64_t k = smallOf(n);
  V list = nilValue;
  for (int64_t i = 0; i < k; i++) list = cons(x, list);
  return list;
}

V forg_b_List_reverse(V xs) {
  V list = nilValue;
  Data *d = dataOf(xs);
  while (d->tag == 1) {
    list = cons(d->fields[0], list);
    d = dataOf(d->fields[1]);
  }
  return list;
}

static V takeCode(V self);

static V takeFrom(V n, V xs) {
  if (compareValues(n, MK_INT(0)) <= 0) return nilValue;
  Data *d = dataOf(xs);
  if (d->tag == 0) return nilValue;
  Thunk *tail = cthunk(takeCode, 2);
  tail->env[1] = forg_sub(n, MK_INT(1));
  tail->env[2] = d->fields[1];
  return cons(d->fields[0], tail);
}

static V takeCode(V self) {
  Thunk *t = self;
  return takeFrom(t->env[1], t->env[2]);
}

V forg_b_List_take(V n, V xs) { return takeFrom(forg_force(n), xs); }

V forg_b_List_cons(V x, V xs) { return cons(x, xs); }

V forg_b_List_sum(V xs) {
  V a = MK_INT(0);
  Data *d = dataOf(xs);
  while (d->tag == 1) {
    a = forg_add(a, d->fields[0]);
    d = dataOf(d->fields[1]);
  }
  return a;
}

static V scanCode(V self);

V forg_b_List_scan(V f, V acc, V xs) {
  Thunk *tail = cthunk(scanCode, 3);
  tail->env[1] = f;
  tail->env[2] = acc;
  tail->env[3] = xs;
  return cons(acc, tail);
}

static V scanCode(V self) {
  Thunk *t = self;
  Data *d = dataOf(t->env[3]);
  if (d->tag == 0) return nilValue;
  Thunk *next = cthunk(apply2Code, 3);
  next->env[1] = t->env[1];
  next->env[2] = d->fields[0];
  next->env[3] = t->env[2];
  return forg_b_List_scan(t->env[1], next, d->fields[1]);
}

static char *cPath(V path) {
  Str *p = strOf(path);
  char *c = allocAtomic((size_t)p->len + 1);
  memcpy(c, p->bytes, (size_t)p->len);
  return c;
}

static Str *quoted(const char *before, V path) {
  Buf b = {0};
  bufC(&b, before);
  bufStr(&b, strOf(path));
  bufC(&b, "'.");
  return bufDone(&b);
}

static int readAll(V path, Buf *out) {
  int fd = open(cPath(path), O_RDONLY);
  if (fd < 0) return 0;
  struct stat st;
  if (fstat(fd, &st) == 0 && S_ISDIR(st.st_mode)) {
    close(fd);
    return 0;
  }
  char chunk[65536];
  for (;;) {
    ssize_t n = read(fd, chunk, sizeof chunk);
    if (n <= 0) break;
    bufAdd(out, chunk, n);
  }
  close(fd);
  return 1;
}

static V readTextAction(V *args) {
  Buf b = {0};
  if (!readAll(args[0], &b)) return err(quoted("Could not find file '", args[0]));
  return ok(bufDone(&b));
}

static V readBytesAction(V *args) {
  Buf b = {0};
  if (!readAll(args[0], &b)) return err(quoted("Could not find file '", args[0]));
  Bytes *by = newBytes(b.len);
  if (b.len) memcpy(by->data, b.data, (size_t)b.len);
  return ok(by);
}

static void writeAll(V path, const void *data, int64_t len) {
  int fd = open(cPath(path), O_WRONLY | O_CREAT | O_TRUNC, 0666);
  if (fd < 0) forg_panic_str(quoted("Could not write file '", path));
  const char *p = data;
  while (len > 0) {
    ssize_t n = write(fd, p, (size_t)len);
    if (n <= 0) break;
    p += n;
    len -= n;
  }
  close(fd);
}

static V writeTextAction(V *args) {
  Str *t = strOf(args[1]);
  writeAll(args[0], t->bytes, t->len);
  return NULL;
}

static V writeBytesAction(V *args) {
  Bytes *b = byteArray(args[1]);
  writeAll(args[0], b->data, b->length);
  return NULL;
}

static V writeAction(V *args) {
  Bytes *b = bytesOf(args[1]);
  writeAll(args[0], b->data, b->length);
  return NULL;
}

static V createFolderAction(V *args) {
  char *path = cPath(args[0]);
  for (char *c = path + 1; *c; c++)
    if (*c == '/') {
      *c = 0;
      mkdir(path, 0777);
      *c = '/';
    }
  mkdir(path, 0777);
  return NULL;
}

static V listAction(V *args) {
  char *path = cPath(args[0]);
  DIR *dir = opendir(path);
  if (!dir) return err(quoted("Could not find a part of the path '", args[0]));
  Vec names = {0};
  struct dirent *e;
  size_t plen = strlen(path);
  while ((e = readdir(dir))) {
    char *full = allocAtomic(plen + strlen(e->d_name) + 2);
    sprintf(full, "%s/%s", path, e->d_name);
    struct stat st;
    if (stat(full, &st) == 0 && S_ISREG(st.st_mode)) vecAdd(&names, strC(e->d_name));
  }
  closedir(dir);
  return ok(listOfVec(&names));
}

static int programArgc;
static char **programArgv;

static V argsAction(V *args) {
  (void)args;
  Vec v = {0};
  for (int i = 1; i < programArgc; i++) vecAdd(&v, strC(programArgv[i]));
  return listOfVec(&v);
}

static V exitAction(V *args) {
  fflush(stdout);
  fflush(stderr);
  _exit((int)smallOf(args[0]));
}

extern char **environ;

static V runAction(V *args) {
  Vec argv = {0};
  vecAdd(&argv, cPath(args[0]));
  Data *d = dataOf(args[1]);
  while (d->tag == 1) {
    vecAdd(&argv, cPath(d->fields[0]));
    d = dataOf(d->fields[1]);
  }
  vecAdd(&argv, NULL);
  fflush(stdout);
  pid_t pid;
  int rc = posix_spawnp(&pid, argv.items[0], NULL, NULL, (char **)argv.items, environ);
  if (rc != 0) {
    Buf b = {0};
    bufC(&b, "Could not start ");
    bufStr(&b, strOf(args[0]));
    bufC(&b, ": ");
    bufC(&b, strerror(rc));
    return err(bufDone(&b));
  }
  int status = 0;
  beginBlocking();
  while (waitpid(pid, &status, 0) < 0 && errno == EINTR) {}
  endBlocking();
  return ok(MK_INT(WIFEXITED(status) ? WEXITSTATUS(status) : 128 + WTERMSIG(status)));
}

V forg_b_Process_run(V program, V args, V k, V w) { return withCall(w, k, "Process.run", runAction, 2, program, args); }

V forg_b_File_readText(V path, V k, V w) { return withCall(w, k, "File.readText", readTextAction, 1, path); }
V forg_b_File_readBytes(V path, V k, V w) { return withCall(w, k, "File.readBytes", readBytesAction, 1, path); }
V forg_b_File_writeText(V path, V text, V w) { return doCall(w, "File.writeText", writeTextAction, 2, path, text); }
V forg_b_File_writeBytes(V path, V bytes, V w) { return doCall(w, "File.writeBytes", writeBytesAction, 2, path, bytes); }
V forg_b_File_write(V path, V bytes, V w) { return doCall(w, "File.write", writeAction, 2, path, bytes); }
V forg_b_File_createFolder(V path, V w) { return doCall(w, "File.createFolder", createFolderAction, 1, path); }
V forg_b_File_list(V path, V k, V w) { return withCall(w, k, "File.list", listAction, 1, path); }
V forg_b_Process_args(V k, V w) { return withCall(w, k, "Process.args", argsAction, 0); }
V forg_b_Process_exit(V code, V w) { return doCall(w, "Process.exit", exitAction, 1, code); }

extern V forg_program(void);

static void dumpGraph(void) {
  if (!graphOn) return;
  fflush(stdout);
  NodeList *nodes = NULL;
  for (NodeList *l = graphNodes; l; l = l->next) nodes = nodeCons(l->node, nodes);
  fputs("-- effect graph --\n", stderr);
  for (int64_t c = 1; c <= callCount; c++) {
    int started = 0;
    for (NodeList *l = nodes; l; l = l->next) {
      Node *n = l->node;
      if (!n->label || !n->graphCall || n->graphCall->id != c) continue;
      if (!started) {
        Str *label = n->graphCall->label;
        if (label) fprintf(stderr, "-- call #%lld %.*s --\n", (long long)c, (int)label->len, label->bytes);
        else fprintf(stderr, "-- call #%lld %s --\n", (long long)c, c == 1 ? "main" : "call");
        started = 1;
      }
      fprintf(stderr, "#%lld %s", (long long)n->id, n->label);
      NodeList *deps = NULL;
      for (NodeList *d = n->graphDeps; d; d = d->next) deps = nodeCons(d->node, deps);
      for (NodeList *d = deps; d; d = d->next) fprintf(stderr, "%s#%lld", d == deps ? " <- " : ", ", (long long)d->node->id);
      fputs("\n", stderr);
    }
  }
  fflush(stderr);
}

static void *runProgram(void *unused) {
  (void)unused;
  becomeRunner(1);
  runProgramWorld(forg_program);
  flushAll();
  dumpGraph();
  return NULL;
}

static void initNames(void) {
  nameNil = strC("Nil");
  nameCons = strC("Cons");
  nameJust = strC("Just");
  nameNothing = strC("Nothing");
  nameOk = strC("Ok");
  nameErr = strC("Err");
  nameEntry = strC("Entry");
  entryNames = alloc(sizeof(Env) + 2 * sizeof(V));
  entryNames->kind = K_ENV;
  entryNames->count = 2;
  entryNames->items[0] = strC("key");
  entryNames->items[1] = strC("value");
  nilValue = mkData0(0, nameNil);
  nothingValue = mkData0(1, nameNothing);
}

int main(int argc, char **argv) {
  GC_INIT();
  GC_expand_hp(firstHeap);
  GC_allow_register_threads();
  becomeRunner(0);
  runnerCount = 1;
  mp_set_memory_functions(gmpAlloc, gmpRealloc, gmpFree);
  programArgc = argc;
  programArgv = argv;
  static char out[1 << 16];
  setvbuf(stdout, out, _IOFBF, sizeof out);
  initNames();
  pthread_attr_t attr;
  pthread_attr_init(&attr);
  pthread_attr_setstacksize(&attr, runnerStack);
  pthread_t thread;
  if (GC_pthread_create(&thread, &attr, runProgram, NULL) != 0) forg_panic("cannot start the main thread");
  GC_pthread_join(thread, NULL);
  flushAll();
  return 0;
}
