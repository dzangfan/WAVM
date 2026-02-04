
#define WAVM_ASTACK_CAPACITY (64ul * 1024ul * 1024ul)
#define WAVM_RSTACK_CAPACITY (64ul * 1024ul * 1024ul)

#define WAVM_GC_MIN_THRESHOLD (1024ul * 1024ul * 1024ul)
#define WAVM_GC_MAX_THRESHOLD (256ul  * 1024ul * 1024ul)
#define WAVM_GC_INC_FACTOR    2

#include <stdarg.h>
#include <stdio.h>
#include <stddef.h>
#include <stdint.h>
#include <stdbool.h>
#include <stdlib.h>
#include <inttypes.h>

/* ┌─────────────┐ */
/* │ Instruction │ */
/* └─────────────┘ */

typedef enum WAVM_op_code : uint8_t {
  WAVM_PUSH , WAVM_LDI , WAVM_LDB    , WAVM_ACC  ,
  WAVM_CLOS , WAVM_LET , WAVM_ENDLET , WAVM_B    ,
  WAVM_BF   , WAVM_ADD , WAVM_SUB    , WAVM_LE   ,
  WAVM_EQ   , WAVM_APP , WAVM_TAPP   , WAVM_MARK ,
  WAVM_GRAB , WAVM_RET , WAVM_DUM    , WAVM_UPD  ,
  WAVM_HALT
} WAVM_op_code_t;

typedef bool     WAVM_bool_t;
typedef int32_t  WAVM_int_t;
typedef uint32_t WAVM_offset_t;

/* ┌─────────────────┐ */
/* │ Runtime objects │ */
/* └─────────────────┘ */

typedef uint64_t WAVM_value_t;
#define QNAN        ((uint64_t)0x7ffc000000000000)
#define TAG_MASK    ((uint64_t)0xffff000000000000)
#define PTR_MASK    ((uint64_t)0x0000ffffffffffff)
#define TAG_OBJ     ((uint64_t)0x7ffc000000000000)
#define TAG_INT     ((uint64_t)0x7ffd000000000000)
#define TAG_MISC    ((uint64_t)0x7ffe000000000000)
#define TAG_EPSILON 1
#define TAG_FALSE   2
#define TAG_TRUE    3
#define VAL_EPSILON (TAG_MISC | TAG_EPSILON)
#define VAL_FALSE   (TAG_MISC | TAG_FALSE)
#define VAL_TRUE    (TAG_MISC | TAG_TRUE)
_Static_assert(sizeof(void*) == sizeof(uint64_t), "WAVM requires a 64-bit architecture.");

#define is_epsilon(v) ((v) == VAL_EPSILON)
#define is_bool(v) (((v) | 1) == VAL_TRUE)
#define is_int(v) (((v) & TAG_MASK) == TAG_INT)
#define is_obj(v) (((v) & TAG_MASK) == TAG_OBJ)

#define mk_epsilon VAL_EPSILON
#define mk_bool(b) ((b) ? VAL_TRUE : VAL_FALSE)
#define mk_int(v)  (TAG_INT | (uint32_t)(v))
#define mk_obj(p)  (TAG_OBJ | ((uint64_t)(uintptr_t)(p) & PTR_MASK))

#define as_bool(v) ((v) == VAL_TRUE)
#define as_int(v)  ((int)(v))
#define as_obj(v)  ((void*)(uintptr_t)(((v) & 0x0000ffffffffffff)))

typedef enum {
  WAVM_OBJ_CLOSURE,
  WAVM_OBJ_ENVIRONMENT,
  WAVM_OBJ_RETURN_FRAME,
} WAVM_object_kind_t;

typedef struct WAVM_object {
  bool marked;
  WAVM_object_kind_t kind;
  struct WAVM_object* next;
} WAVM_object_t;

/*
 * [0]    : WAVM_value_t* = the next address of the last element.
 * [1...] : WAVM_value_t  = values stored in the environment.
 */
typedef WAVM_value_t* WAVM_object_env_t;

typedef struct WAVM_object_clos {
  WAVM_op_code_t* addr;
  WAVM_object_env_t env;
} WAVM_object_clos_t;

typedef struct WAVM_frame {
  WAVM_op_code_t* addr;
  WAVM_object_env_t env;
  size_t cache_size;
} WAVM_object_frame_t;

/* ┌────────────────┐ */
/* │ Runtime System │ */
/* └────────────────┘ */

static WAVM_value_t astack[WAVM_ASTACK_CAPACITY];
static WAVM_value_t rstack[WAVM_RSTACK_CAPACITY];
static WAVM_value_t* astack_end = astack + WAVM_ASTACK_CAPACITY;
static WAVM_value_t* rstack_end = rstack + WAVM_RSTACK_CAPACITY;

/* ┌────────────────────┐ */
/* │ Garbage Collection │ */
/* └────────────────────┘ */

static size_t gc_allocated_bytes = 0;
static size_t gc_threshold       = WAVM_GC_MIN_THRESHOLD;
static WAVM_object_t* objects    = NULL;

void WAVM_mark_value(WAVM_value_t value) {
  if (!is_obj(value)) return;
  WAVM_object_t* header = (WAVM_object_t*)as_obj(value) - 1;
#define mark_value_guard()						\
  do { if (header->marked) return; header->marked = true; } while (0)
  switch (header->kind) {
  case WAVM_OBJ_CLOSURE:
    mark_value_guard();
    header = (WAVM_object_t*)((WAVM_object_clos_t*)(header + 1))->env - 1;
    goto mark_environment;
  case WAVM_OBJ_RETURN_FRAME:
    mark_value_guard();
    header = (WAVM_object_t*)((WAVM_object_frame_t*)(header + 1))->env - 1;
  case WAVM_OBJ_ENVIRONMENT: mark_environment:
    mark_value_guard();
    WAVM_object_env_t env = (WAVM_object_env_t)(header + 1);
    WAVM_value_t* penv = *(WAVM_value_t**)env;
    while (--penv > env) WAVM_mark_value(*penv);
  }
}

void WAVM_run_GC(WAVM_value_t accu, WAVM_value_t* asp, WAVM_value_t* rsp,
		 WAVM_object_env_t perenv) {
  for (WAVM_object_t* obj = objects; obj != NULL; obj = obj->next)
    obj->marked = false;
  
  WAVM_mark_value(accu);
  while (--asp >= astack) WAVM_mark_value(*asp);
  while (--rsp >= rstack) WAVM_mark_value(*rsp);
  for (WAVM_value_t* penv = *(WAVM_value_t**)perenv; --penv > perenv; )
    WAVM_mark_value(*penv);

  WAVM_object_t* prev_obj = NULL;
  WAVM_object_t* cur_obj = objects;
  objects = NULL;
  while (cur_obj != NULL) {
    if (cur_obj->marked) {
      if (!objects) objects = cur_obj;
      if (prev_obj) prev_obj->next = cur_obj;
      prev_obj = cur_obj;
      cur_obj = cur_obj->next;
      continue;
    }
    WAVM_object_t* obj = cur_obj;
    cur_obj = cur_obj->next;

    switch (obj->kind) {
    case WAVM_OBJ_CLOSURE:
      gc_allocated_bytes -= sizeof(WAVM_object_clos_t);
      break;
    case WAVM_OBJ_ENVIRONMENT:
      { WAVM_object_env_t start = (WAVM_object_env_t)(obj + 1);
	WAVM_value_t* end = *(WAVM_value_t**)start;
	gc_allocated_bytes -= sizeof(WAVM_value_t) * (end - start + 1);
	break;
      }
    case WAVM_OBJ_RETURN_FRAME:
      gc_allocated_bytes -= sizeof(WAVM_object_frame_t);
      break;
    }
    free(obj);
  }
  if (prev_obj) prev_obj->next = NULL;
  

  size_t maybe_gc_threshold = gc_allocated_bytes * WAVM_GC_INC_FACTOR;
  if (maybe_gc_threshold > WAVM_GC_MAX_THRESHOLD)
    maybe_gc_threshold = WAVM_GC_MAX_THRESHOLD;
  else if (maybe_gc_threshold < WAVM_GC_MIN_THRESHOLD)
    maybe_gc_threshold = WAVM_GC_MIN_THRESHOLD;
}

void* WAVM_alloc(size_t sz, WAVM_object_kind_t kind) {
  size_t obj_sz = sz + sizeof(WAVM_object_t);
  WAVM_object_t* obj = malloc(obj_sz);
  obj->kind = kind;
  obj->next = objects;
  objects   = obj;
  gc_allocated_bytes += sizeof(WAVM_object_t);
  return obj + 1;
}

WAVM_value_t WAVM_make_clos(WAVM_op_code_t* addr, WAVM_object_env_t env) {
  WAVM_object_clos_t* clos =
    WAVM_alloc(sizeof(WAVM_object_clos_t), WAVM_OBJ_CLOSURE);
  clos->addr = addr;
  clos->env  = env;
  return mk_obj(clos);
}

WAVM_object_env_t WAVM_make_environment(size_t sz) {
  WAVM_object_env_t env =
    WAVM_alloc((sz + 1) * sizeof(WAVM_value_t), WAVM_OBJ_ENVIRONMENT);
  *(WAVM_value_t**)env = env + sz + 1;
  return env;
}

WAVM_object_frame_t* WAVM_make_frame(WAVM_op_code_t* addr, WAVM_object_env_t env,
				     size_t cache_size) {
  WAVM_object_frame_t* frame =
    WAVM_alloc(sizeof(WAVM_object_frame_t), WAVM_OBJ_RETURN_FRAME);
  frame->addr = addr;
  frame->env  = env;
  frame->cache_size = cache_size;
  return frame;
}

/* ┌─────────────┐ */
/* │ Interpreter │ */
/* └─────────────┘ */

void error(char *fmt, ... ) {
  va_list ap;
  va_start(ap, fmt);
  vfprintf(stderr, fmt, ap);
  fprintf(stderr, "\n");
  exit(1);
}

WAVM_value_t run(void* prog) {

  static void* dispatch_table[] = {
    [WAVM_PUSH]   = &&OP_WAVM_PUSH,
    [WAVM_LDI]    = &&OP_WAVM_LDI,
    [WAVM_LDB]    = &&OP_WAVM_LDB,
    [WAVM_ACC]    = &&OP_WAVM_ACC,
    [WAVM_CLOS]   = &&OP_WAVM_CLOS,
    [WAVM_LET]    = &&OP_WAVM_LET,
    [WAVM_ENDLET] = &&OP_WAVM_ENDLET,
    [WAVM_B]      = &&OP_WAVM_B,
    [WAVM_BF]     = &&OP_WAVM_BF,
    [WAVM_ADD]    = &&OP_WAVM_ADD,
    [WAVM_SUB]    = &&OP_WAVM_SUB,
    [WAVM_LE]     = &&OP_WAVM_LE,
    [WAVM_EQ]     = &&OP_WAVM_EQ,
    [WAVM_APP]    = &&OP_WAVM_APP,
    [WAVM_TAPP]   = &&OP_WAVM_TAPP,
    [WAVM_MARK]   = &&OP_WAVM_MARK,
    [WAVM_GRAB]   = &&OP_WAVM_GRAB,
    [WAVM_RET]    = &&OP_WAVM_RET,
    [WAVM_DUM]    = &&OP_WAVM_DUM,
    [WAVM_UPD]    = &&OP_WAVM_UPD,
    [WAVM_HALT]   = &&OP_WAVM_HALT,
  };

  WAVM_op_code_t* pc    = prog;
  WAVM_value_t accu     = 0;
  WAVM_value_t* asp     = astack;
  WAVM_value_t* rsp     = rstack;
  size_t cache_size     = 0;
#define nullenv() WAVM_make_environment(0)
  WAVM_object_env_t env = nullenv();

#define Try_GC()				\
  do {						\
    if (gc_allocated_bytes > gc_threshold)	\
      WAVM_run_GC(accu, asp, rsp, env);		\
  } while (0)

#define Dispatch() goto *dispatch_table[*pc++]

#define Heapify()							\
  do {									\
    if (cache_size != 0) {						\
      WAVM_value_t* env_tl = *(WAVM_value_t**)env;			\
      WAVM_object_env_t env_ =						\
	WAVM_make_environment(cache_size + (env_tl - env) - 1);		\
      WAVM_value_t* dest = env_ + 1;					\
      for (; cache_size > 0; --cache_size) *(dest++) = *--rsp;		\
      for (WAVM_value_t* vp = env + 1; vp < env_tl; ) *(dest++) = *(vp++); \
      env = env_;							\
    }									\
  } while(0)

#define IBiop(output, op)			\
  do {						\
    WAVM_value_t lhs = accu;			\
    WAVM_value_t rhs = *--asp;			\
    accu = output(as_int(lhs) op as_int(rhs));	\
  } while (0)

#define lookup(idx) \
  (((idx) < cache_size) ? *(rsp - 1 - (idx))	\
   : *(env + 1 + (idx) - cache_size))

#define Check_astack(sz)						\
  do {									\
    if (asp + (sz) >= astack_end)					\
      error("WAVM Return-Stack Overflow (%d)", (asp - astack) + (sz));	\
  } while (0)

#define Check_rstack(sz)						\
  do {									\
    if (rsp + (sz) >= rstack_end)					\
      error("WAVM Return-Stack Overflow (%d)", (rsp - rstack) + (sz));	\
  } while (0)

  Dispatch();

 OP_WAVM_PUSH:
  Check_astack(1);
  *(asp++) = accu;
  Dispatch();
  
 OP_WAVM_LDI:
  accu = mk_int(*(WAVM_int_t*)pc);
  pc += sizeof(WAVM_int_t);
  Dispatch();
  
 OP_WAVM_LDB:
  accu = mk_bool(*(WAVM_bool_t*)pc);
  pc += sizeof(WAVM_bool_t);
  Dispatch();
  
 OP_WAVM_ACC:
  {
    WAVM_offset_t idx = *(WAVM_offset_t*)pc;
    pc += sizeof(WAVM_offset_t);
    accu = lookup(idx);
    Dispatch();
  }
 OP_WAVM_CLOS:
  {
    Try_GC();
    Heapify();
    WAVM_offset_t offset = *(WAVM_offset_t*)pc;
    pc += sizeof(WAVM_offset_t);
    accu = WAVM_make_clos(prog + offset, env);
    Dispatch();
  }
 OP_WAVM_LET:
  Check_rstack(1);
  *(rsp++) = accu;
  ++cache_size;
  Dispatch();

 OP_WAVM_ENDLET:
  if (cache_size != 0) {
    --rsp;
    --cache_size; 
  } else {
    WAVM_value_t* vp = *(WAVM_value_t**)env;
    cache_size = (vp - env) - 1;
    Check_rstack(cache_size);
    while (vp > env) *(rsp++) = *--vp;
    env = nullenv();
  }
  Dispatch();
    
 OP_WAVM_B:
  {
    WAVM_offset_t offset = *(WAVM_offset_t*)pc;
    pc = prog + offset;
    Dispatch();
  }
 OP_WAVM_BF:
  {
    WAVM_offset_t offset = *(WAVM_offset_t*)pc;
    if (as_bool(accu))
      pc += sizeof(WAVM_offset_t);
    else
      pc = prog + offset;
    Dispatch();
  }
 OP_WAVM_ADD:
  IBiop(mk_int, +);
  Dispatch();
  
 OP_WAVM_SUB:
  IBiop(mk_int, -);
  Dispatch();

 OP_WAVM_LE:
  IBiop(mk_bool, <=);
  Dispatch();
  
 OP_WAVM_EQ:
  IBiop(mk_bool, ==);
  Dispatch();
  
 OP_WAVM_APP:
  {
    Check_rstack(2);
    Try_GC();
    WAVM_object_clos_t* fun = as_obj(accu);
    *(rsp++) = mk_obj(WAVM_make_frame(pc, env, cache_size));
    *(rsp++) = *--asp;
    cache_size = 1;
    env = fun->env;
    pc = fun->addr;
    Dispatch();
  }
  
 OP_WAVM_TAPP:
  {
    WAVM_object_clos_t* fun = as_obj(accu);
    rsp = rsp - cache_size + 1;
    *(rsp - 1) = *--asp;
    cache_size = 1;
    env = fun->env;
    pc = fun->addr;
    Dispatch();
  }
 OP_WAVM_MARK:
  {
    Check_astack(1);
    *(asp++) = mk_epsilon;
    Dispatch();
  }
 OP_WAVM_GRAB:
  {
    WAVM_value_t arg = *--asp;
    if (!is_epsilon(arg)) {
      Check_rstack(1);
      *(rsp++) = arg;
      ++cache_size;
    } else {
      Try_GC();
      Heapify();
      accu = WAVM_make_clos(pc, env);
      WAVM_object_frame_t* frame = as_obj(*--rsp);
      pc = frame->addr;
      env = frame->env;
      cache_size = frame->cache_size;
    }
    Dispatch();
  }
 OP_WAVM_RET:
  {
    WAVM_value_t arg = *--asp;
    if (!is_epsilon(arg)) {
      WAVM_object_clos_t* fun = as_obj(accu);
      rsp = rsp - cache_size + 1;
      *(rsp - 1) = arg;
      cache_size = 1;
      env = fun->env;
      pc = fun->addr;
    } else {
      WAVM_object_frame_t* frame = as_obj(*(rsp = rsp - cache_size - 1));
      env = frame->env;
      cache_size = frame->cache_size;
      pc = frame->addr;
    }
    Dispatch();
  }
 OP_WAVM_DUM:
  {
    Try_GC();
    WAVM_offset_t count = *(WAVM_offset_t*)pc;
    pc += sizeof(WAVM_offset_t);
    Check_rstack(count);
    for (size_t i = 0; i < count; ++i)
      *(rsp++) = WAVM_make_clos(NULL, NULL);
    cache_size += count;
    Dispatch();
  }
 OP_WAVM_UPD:
  {
    WAVM_offset_t idx = *(WAVM_offset_t*)pc;
    pc += sizeof(WAVM_offset_t);
    WAVM_object_clos_t* dummy = as_obj(lookup(idx));
    WAVM_object_clos_t* fun   = as_obj(accu);
    dummy->addr = fun->addr;
    dummy->env  = fun->env;
    Dispatch();
  }
 OP_WAVM_HALT:
  return accu;
}

int main(int argc, char** argv) {
  if (argc != 2) {
    fprintf(stderr, "Usage: %s <filename>\n", argv[0]);
    return 1;
  }

  FILE* fp = fopen(argv[1], "r");
  if (fp == NULL) {
    fprintf(stderr, "Failed to open %s", argv[1]);
    return 1;
  }
  fseek(fp, 0, SEEK_END);
  size_t sz = ftell(fp);
  rewind(fp);
  uint8_t* code = malloc(sz);
  fread(code, 1, sz, fp);
  fclose(fp);
  WAVM_value_t result = run(code);
  if (is_epsilon(result))
    printf("#<eps>");
  else if (is_bool(result))
    printf("%s", as_bool(result) ? "true" : "false");
  else if (is_int(result))
    printf("%d", as_int(result));
  else {
    void* obj = as_obj(result);
    WAVM_object_t* header = (WAVM_object_t*)obj - 1;
    switch (header->kind) {
    case WAVM_OBJ_CLOSURE:
      {
	WAVM_object_clos_t* clos = obj;
	printf("#<fun(#%zu,%zu)>", clos->addr - code,
	       *(WAVM_value_t**)(clos->env) - clos->env - 1);
	break;
      }
    default:
      error("Invalid result");
    }
  }
}
