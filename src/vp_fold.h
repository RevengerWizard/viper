/*
** vp_fold.h
** Constant folding
*/

#ifndef _VP_FOLD_H
#define _VP_FOLD_H

#include <stdbool.h>
#include <stdint.h>

/*
** Constant value
** Canonical form: integers and bool are kept in u64/i64, sign-extended
** (signed) or zero-extended (unsigned/bool) from their width. Narrow members
** alias the low bytes (little-endian targets only). Input values are
** re-normalised on load, so stale upper bytes are harmless.
*/
typedef union Val
{
    bool b;
    uint8_t u8;
    int8_t i8;
    uint16_t u16;
    int16_t i16;
    uint32_t u32;
    int32_t i32;
    uint64_t u64;
    int64_t i64;
    float f32;
    double f64;
} Val;

/*
** Operators
** Order is load-bearing: it mirrors ExprKind (EX_ADD..EX_OR, EX_NEG..EX_NOT),
** IrKind (IR_ADD..IR_RSHIFT, IR_NEG..IR_BNOT) and CondKind (COND_EQ..COND_GT)
** so callers convert by subtraction. Each of those headers static-asserts
** its own mapping; do not reorder without updating them.
*/
typedef enum FoldOp
{
    /* Binary */
    FOLD_ADD, FOLD_SUB, FOLD_MUL, FOLD_DIV, FOLD_MOD,
    FOLD_BAND, FOLD_BOR, FOLD_BXOR, FOLD_SHL, FOLD_SHR,
    /* Comparisons: result is bool (0/1) in the u64 member */
    FOLD_EQ, FOLD_NE, FOLD_LT, FOLD_LE, FOLD_GE, FOLD_GT,
    /* Logical (non-short-circuit, both operands already constant) */
    FOLD_LAND, FOLD_LOR,
    /* Unary */
    FOLD_NEG, FOLD_BNOT, FOLD_LNOT,
} FoldOp;

/* Scalar class */
typedef enum FoldCls
{
    FC_BOOL,
    FC_SINT,
    FC_UINT,
    FC_FLT,
} FoldCls;

/* Scalar type description: width in bits (1 for bool, 32/64 for floats) */
typedef struct FoldTy
{
    uint8_t bits;
    uint8_t cls;
} FoldTy;

#define FOLD_BOOL ((FoldTy){1, FC_BOOL})
#define FOLD_I8   ((FoldTy){8, FC_SINT})
#define FOLD_I16  ((FoldTy){16, FC_SINT})
#define FOLD_I32  ((FoldTy){32, FC_SINT})
#define FOLD_I64  ((FoldTy){64, FC_SINT})
#define FOLD_U8   ((FoldTy){8, FC_UINT})
#define FOLD_U16  ((FoldTy){16, FC_UINT})
#define FOLD_U32  ((FoldTy){32, FC_UINT})
#define FOLD_U64  ((FoldTy){64, FC_UINT})
#define FOLD_F32  ((FoldTy){32, FC_FLT})
#define FOLD_F64  ((FoldTy){64, FC_FLT})

/* Evaluation result. Anything but FOLD_OK leaves *out untouched */
typedef enum FoldRes
{
    FOLD_OK,
    FOLD_OVERFLOW,  /* Result not representable in type */
    FOLD_DIV0,      /* Division/modulo by zero (also float) */
    FOLD_SHIFT,     /* Negative or >= width shift count */
    FOLD_INVALID,   /* Operation not defined for this type */
} FoldRes;

/* Algebraic identity, for non-constant folding of `x op c` */
typedef enum FoldId
{
    FOLD_ID_NONE,
    FOLD_ID_LHS,        /* Result is the left operand */
    FOLD_ID_RHS,        /* Result is the right operand */
    FOLD_ID_ZERO,       /* Result is integer zero */
    FOLD_ID_NEG_LHS,    /* Result is -lhs */
    FOLD_ID_NEG_RHS,    /* Result is -rhs */
} FoldId;

FoldRes vp_fold_bin(FoldOp op, FoldTy t, Val a, Val b, Val* out);
FoldRes vp_fold_un(FoldOp op, FoldTy t, Val a, Val* out);
FoldRes vp_fold_cast(FoldTy from, FoldTy to, Val a, Val* out);
FoldId vp_fold_identity(FoldOp op, FoldTy t, bool lc, Val l, bool rc, Val r);

#endif