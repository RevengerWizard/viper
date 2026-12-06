/*
** vp_fold.c
** Constant folding
*/

#include <math.h>

#include "vp_fold.h"

/* -- Helpers ------------------------------------------------------- */

static inline uint64_t f_mask(unsigned bits)
{
    return bits >= 64 ? ~(uint64_t)0 : (((uint64_t)1 << bits) - 1);
}

static inline int64_t f_sext(uint64_t v, unsigned bits)
{
    if(bits >= 64)
        return (int64_t)v;
    uint64_t m = (uint64_t)1 << (bits - 1);
    v &= f_mask(bits);
    return (int64_t)((v ^ m) - m);
}

static inline int64_t f_smin(unsigned bits)
{
    return bits >= 64 ? INT64_MIN : -(int64_t)((uint64_t)1 << (bits - 1));
}

/* Canonical integer/bool value from raw bits */
static inline Val f_mkint(FoldTy t, uint64_t raw)
{
    Val v;
    v.u64 = t.cls == FC_SINT ? (uint64_t)f_sext(raw, t.bits) : (raw & f_mask(t.bits));
    return v;
}

static inline Val f_mkflo(FoldTy t, double d)
{
    Val v;
    v.u64 = 0;
    if(t.bits == 32)
        v.f32 = (float)d;
    else
        v.f64 = d;
    return v;
}

/* Load: zero-extended raw bits (bool/uint/sint) */
static inline uint64_t f_ldu(FoldTy t, Val v)
{
    if(t.cls == FC_BOOL)
        return v.b ? 1 : 0;
    return v.u64 & f_mask(t.bits);
}

/* Load: sign-extended */
static inline int64_t f_lds(FoldTy t, Val v)
{
    return f_sext(v.u64, t.bits);
}

static inline double f_ldf(FoldTy t, Val v)
{
    return t.bits == 32 ? (double)v.f32 : v.f64;
}

static inline bool f_truth(FoldTy t, Val v)
{
    return t.cls == FC_FLT ? f_ldf(t, v) != 0.0 : f_ldu(t, v) != 0;
}

static inline Val f_mkbool(bool b)
{
    Val v;
    v.u64 = b ? 1 : 0;
    return v;
}

/* -- Binary operators ---------------------------------------------- */

static FoldRes fold_bin_int(FoldOp op, FoldTy t, Val a, Val b, Val* out)
{
    const unsigned n = t.bits;
    const bool sg = t.cls == FC_SINT;
    const uint64_t ua = f_ldu(t, a), ub = f_ldu(t, b);
    const int64_t sa = sg ? f_sext(ua, n) : 0, sb = sg ? f_sext(ub, n) : 0;

    /* Bool only supports bitwise and comparisons */
    if(t.cls == FC_BOOL)
    {
        switch(op)
        {
        case FOLD_ADD: case FOLD_SUB: case FOLD_MUL: case FOLD_DIV:
        case FOLD_MOD: case FOLD_SHL: case FOLD_SHR:
            return FOLD_INVALID;
        default: break;
        }
    }

    switch(op)
    {
    case FOLD_ADD: case FOLD_SUB: case FOLD_MUL:
        if(sg)
        {
            int64_t r;
            bool of = op == FOLD_ADD ? __builtin_add_overflow(sa, sb, &r) :
                      op == FOLD_SUB ? __builtin_sub_overflow(sa, sb, &r) :
                                       __builtin_mul_overflow(sa, sb, &r);
            if(of || r != f_sext((uint64_t)r, n))
                return FOLD_OVERFLOW;
            *out = f_mkint(t, (uint64_t)r);
        }
        else
        {
            uint64_t r;
            bool of = op == FOLD_ADD ? __builtin_add_overflow(ua, ub, &r) :
                      op == FOLD_SUB ? __builtin_sub_overflow(ua, ub, &r) :
                                       __builtin_mul_overflow(ua, ub, &r);
            if(of || (r & ~f_mask(n)))
                return FOLD_OVERFLOW;
            *out = f_mkint(t, r);
        }
        return FOLD_OK;

    case FOLD_DIV: case FOLD_MOD:
        if(ub == 0)
            return FOLD_DIV0;
        if(sg)
        {
            if(sa == f_smin(n) && sb == -1)
                return FOLD_OVERFLOW;
            *out = f_mkint(t, (uint64_t)(op == FOLD_DIV ? sa / sb : sa % sb));
        }
        else
        {
            *out = f_mkint(t, op == FOLD_DIV ? ua / ub : ua % ub);
        }
        return FOLD_OK;

    case FOLD_SHL: case FOLD_SHR:
    {
        if(sg && sb < 0)
            return FOLD_SHIFT;
        uint64_t cnt = sg ? (uint64_t)sb : ub;
        if(cnt >= n)
            return FOLD_SHIFT;
        if(op == FOLD_SHL)
            *out = f_mkint(t, ua << cnt);
        else
            *out = f_mkint(t, sg ? (uint64_t)(sa >> cnt) : (ua >> cnt));
        return FOLD_OK;
    }

    case FOLD_BAND: *out = f_mkint(t, ua & ub); return FOLD_OK;
    case FOLD_BOR:  *out = f_mkint(t, ua | ub); return FOLD_OK;
    case FOLD_BXOR: *out = f_mkint(t, ua ^ ub); return FOLD_OK;

    case FOLD_EQ: *out = f_mkbool(ua == ub); return FOLD_OK;
    case FOLD_NE: *out = f_mkbool(ua != ub); return FOLD_OK;
    case FOLD_LT: *out = f_mkbool(sg ? sa < sb : ua < ub); return FOLD_OK;
    case FOLD_LE: *out = f_mkbool(sg ? sa <= sb : ua <= ub); return FOLD_OK;
    case FOLD_GT: *out = f_mkbool(sg ? sa > sb : ua > ub); return FOLD_OK;
    case FOLD_GE: *out = f_mkbool(sg ? sa >= sb : ua >= ub); return FOLD_OK;

    default:
        return FOLD_INVALID;
    }
}

static FoldRes fold_bin_flo(FoldOp op, FoldTy t, Val a, Val b, Val* out)
{
    const double x = f_ldf(t, a), y = f_ldf(t, b);
    double r;
    switch(op)
    {
    case FOLD_ADD: r = x + y; break;
    case FOLD_SUB: r = x - y; break;
    case FOLD_MUL: r = x * y; break;
    case FOLD_DIV:
        if(y == 0.0)
            return FOLD_DIV0;
        r = x / y;
        break;
    case FOLD_EQ: *out = f_mkbool(x == y); return FOLD_OK;
    case FOLD_NE: *out = f_mkbool(x != y); return FOLD_OK;
    case FOLD_LT: *out = f_mkbool(x < y); return FOLD_OK;
    case FOLD_LE: *out = f_mkbool(x <= y); return FOLD_OK;
    case FOLD_GT: *out = f_mkbool(x > y); return FOLD_OK;
    case FOLD_GE: *out = f_mkbool(x >= y); return FOLD_OK;
    default:
        return FOLD_INVALID;
    }
    /*
    ** Computing float32 in double then rounding is exact for + - * /
    ** (double has more than 2*24+2 significand bits).
    */
    Val v = f_mkflo(t, r);
    double rr = f_ldf(t, v);
    if(isfinite(x) && isfinite(y) && !isfinite(rr))
        return FOLD_OVERFLOW;
    *out = v;
    return FOLD_OK;
}

/* Operand is `a op b`, in type `t`. Comparisons and logicals yield bool. */
FoldRes vp_fold_bin(FoldOp op, FoldTy t, Val a, Val b, Val* out)
{
    if(op >= FOLD_NEG)
        return FOLD_INVALID;
    if(op == FOLD_LAND || op == FOLD_LOR)
    {
        bool x = f_truth(t, a), y = f_truth(t, b);
        *out = f_mkbool(op == FOLD_LAND ? (x && y) : (x || y));
        return FOLD_OK;
    }
    return t.cls == FC_FLT ? fold_bin_flo(op, t, a, b, out)
                           : fold_bin_int(op, t, a, b, out);
}

/* -- Unary operators ----------------------------------------------- */

/* Unary FOLD_NEG, FOLD_BNOT, FOLD_LNOT */
FoldRes vp_fold_un(FoldOp op, FoldTy t, Val a, Val* out)
{
    switch(op)
    {
    case FOLD_LNOT:
        *out = f_mkbool(!f_truth(t, a));
        return FOLD_OK;
    case FOLD_NEG:
        if(t.cls == FC_FLT)
        {
            *out = f_mkflo(t, -f_ldf(t, a));
            return FOLD_OK;
        }
        if(t.cls != FC_SINT)
            return FOLD_INVALID;
        {
            int64_t s = f_lds(t, a);
            if(s == f_smin(t.bits))
                return FOLD_OVERFLOW;
            *out = f_mkint(t, (uint64_t)-s);
            return FOLD_OK;
        }
    case FOLD_BNOT:
        if(t.cls != FC_SINT && t.cls != FC_UINT)
            return FOLD_INVALID;
        *out = f_mkint(t, ~f_ldu(t, a));
        return FOLD_OK;
    default:
        return FOLD_INVALID;
    }
}

/* -- Conversions --------------------------------------------------- */

/* Value conversion. Int->int wraps; float->int and f64->f32 must be exact
** in range, otherwise FOLD_OVERFLOW. */
FoldRes vp_fold_cast(FoldTy from, FoldTy to, Val a, Val* out)
{
    if(to.cls == FC_BOOL)
    {
        *out = f_mkbool(f_truth(from, a));
        return FOLD_OK;
    }

    if(to.cls == FC_FLT)
    {
        double d;
        if(from.cls == FC_FLT)
        {
            d = f_ldf(from, a);
            if(to.bits == 32 && isfinite(d) && !isfinite((float)d))
                return FOLD_OVERFLOW;
        }
        else if(from.cls == FC_SINT)
        {
            /* Convert directly to the target format: no double rounding */
            int64_t s = f_lds(from, a);
            d = to.bits == 32 ? (double)(float)s : (double)s;
        }
        else
        {
            uint64_t u = f_ldu(from, a);
            d = to.bits == 32 ? (double)(float)u : (double)u;
        }
        *out = f_mkflo(to, d);
        return FOLD_OK;
    }

    /* To integer */
    uint64_t raw;
    if(from.cls == FC_FLT)
    {
        double x = trunc(f_ldf(from, a));
        if(isnan(x))
            return FOLD_OVERFLOW;
        if(to.cls == FC_SINT)
        {
            double lim = ldexp(1.0, (int)to.bits - 1);
            if(!(x >= -lim && x < lim))
                return FOLD_OVERFLOW;
            raw = (uint64_t)(int64_t)x;
        }
        else
        {
            if(!(x >= 0.0 && x < ldexp(1.0, (int)to.bits)))
                return FOLD_OVERFLOW;
            raw = (uint64_t)x;
        }
    }
    else if(from.cls == FC_SINT)
    {
        raw = (uint64_t)f_lds(from, a);
    }
    else
    {
        raw = f_ldu(from, a);
    }
    *out = f_mkint(to, raw);
    return FOLD_OK;
}

/* -- Identities ---------------------------------------------------- */

/* Identities where at most one operand is constant (lc/rc tell which). */
FoldId vp_fold_identity(FoldOp op, FoldTy t, bool lc, Val l, bool rc, Val r)
{
    if(t.cls == FC_BOOL)
        return FOLD_ID_NONE;

    if(t.cls == FC_FLT)
    {
        /* Only exact identities: x*1, 1*x, x/1 (x*0, x+0 are wrong for NaN/-0) */
        bool l1 = lc && f_ldf(t, l) == 1.0, r1 = rc && f_ldf(t, r) == 1.0;
        if(op == FOLD_MUL)
        {
            if(r1) return FOLD_ID_LHS;
            if(l1) return FOLD_ID_RHS;
        }
        else if(op == FOLD_DIV && r1)
        {
            return FOLD_ID_LHS;
        }
        return FOLD_ID_NONE;
    }

    const bool sg = t.cls == FC_SINT;
    const uint64_t all = f_mask(t.bits);
    bool lz = lc && f_ldu(t, l) == 0, rz = rc && f_ldu(t, r) == 0;
    bool l1 = lc && f_ldu(t, l) == 1, r1 = rc && f_ldu(t, r) == 1;
    bool lm = lc && f_ldu(t, l) == all, rm = rc && f_ldu(t, r) == all;

    switch(op)
    {
    case FOLD_ADD:
        if(lz) return FOLD_ID_RHS;
        if(rz) return FOLD_ID_LHS;
        break;
    case FOLD_SUB:
        if(rz) return FOLD_ID_LHS;
        if(lz) return FOLD_ID_NEG_RHS;
        break;
    case FOLD_MUL:
        if(lz || rz) return FOLD_ID_ZERO;
        if(l1) return FOLD_ID_RHS;
        if(r1) return FOLD_ID_LHS;
        if(sg)
        {
            if(lm) return FOLD_ID_NEG_RHS;
            if(rm) return FOLD_ID_NEG_LHS;
        }
        break;
    case FOLD_DIV:
        /* x/0 is left alone for the caller to diagnose or trap at runtime */
        if(r1) return FOLD_ID_LHS;
        break;
    case FOLD_MOD:
        if(r1) return FOLD_ID_ZERO;
        break;
    case FOLD_BAND:
        if(lz || rz) return FOLD_ID_ZERO;
        if(lm) return FOLD_ID_RHS;
        if(rm) return FOLD_ID_LHS;
        break;
    case FOLD_BOR: case FOLD_BXOR:
        if(lz) return FOLD_ID_RHS;
        if(rz) return FOLD_ID_LHS;
        break;
    case FOLD_SHL: case FOLD_SHR:
        if(rz) return FOLD_ID_LHS;
        if(lz) return FOLD_ID_ZERO;
        break;
    default:
        break;
    }
    return FOLD_ID_NONE;
}