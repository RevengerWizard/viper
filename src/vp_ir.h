/*
** vp_ir.h
** Intermediate Representation
*/

#ifndef _VP_IR_H
#define _VP_IR_H

#include "vp_str.h"
#include "vp_type.h"
#include "vp_vec.h"
#include "vp_fold.h"

/* Frame offset */
typedef struct FrameInfo
{
    int32_t ofs;
} FrameInfo;

/* Virtual register flags */
#define VRFDEF(_) \
    _(CONST, 0)         /* Integer constant */ \
    _(FLO, 1)           /* Float */ \
    _(REF, 2)           /* Reference & */ \
    _(PARAM, 3)         /* Function parameter */ \
    _(STACK_PARAM, 4)   /* Stack parameter (spilled) */ \
    _(SPILL, 5)         /* Spilled register */ \
    _(NO_SPILL, 6)      /* Stop spilling */ \
    _(UNUSED, 7)        /* Discarded registers */ \

#define VRF_MASK (VRF_FLO)

enum
{
#define VRFENUM(name, bit) VRF_##name = (1 << bit),
    VRFDEF(VRFENUM)
#undef VRFENUM
};

#define vrf_const(vr) ((vr)->flag & VRF_CONST)
#define vrf_flo(vr) ((vr)->flag & VRF_FLO)
#define vrf_spill(vr) ((vr)->flag & VRF_SPILL)

/* Size of a virtual register */
typedef enum VRSize
{
    VRSize1,
    VRSize2,
    VRSize4,
    VRSize8,
} VRSize;

#define REG_NO ((uint32_t)-1)

/* Virtual register */
typedef struct VReg
{
    VRSize vsize;
    uint8_t flag;
    union
    {
        /* Non-const */
        struct
        {
            uint32_t virt;  /* Virtual reg number */
            uint32_t phys;  /* Physical reg number */
            uint32_t param; /* Index of function parameter register, if any */
            FrameInfo fi;   /* Frame info for spilled register */
        };
        /* Constant */
        int64_t i64;
        double n;
    };
} VReg;

/* Viper IR instructions */
#define IRDEF(_) \
    _(BOFS, dst)    /* dst = [rbp + offset] */ \
    _(IOFS, dst)    /* dst = [rip + label] */ \
    _(SOFS, dst)    /* dst = [rsp + offset] */ \
    _(MOV, d12)     /* dst = src1 */ \
    _(STORE, d12)   /* [src2] = src1 */ \
    _(LOAD, d12)    /* dst = [src1] */ \
    _(STORE_S, ___) /* [src2 (spill)] = src1 */ \
    _(LOAD_S, ___)  /* dst = [src1 (spill)] */ \
    _(RET, src1) /* ret = src1 */ \
    _(COND, d12) /* dst = src1 cond src2 ? 1 : 0 */ \
    _(JMP, d12) \
    _(TJMP, d12) \
    _(PUSHARG, d12) \
    _(CALL, d12) \
    _(CAST, d12) /* dst <- cast(src1) */ \
    _(KEEP, d12) /* keep dst, src1, src2 */ \
    _(ASM, d12) \
    /* Binary operators */ \
    /* dst = src1 op src2 */ \
    _(ADD, d12) _(SUB, d12) \
    _(MUL, d12) _(DIV, d12) _(MOD, d12) \
    _(BAND, d12) _(BOR, d12) _(BXOR, d12) \
    _(LSHIFT, d12) _(RSHIFT, d12) \
    /* Unary operators */ \
    /* dst = op src1 */ \
    _(NEG, d12) \
    _(BNOT, d12)

typedef enum IrKind
{
#define IRENUM(name, sp) IR_##name,
    IRDEF(IRENUM)
#undef IRENUM
} IrKind;

/* Condition flags (lower bits) */
typedef enum CondKind
{
    COND_NONE,
    COND_ANY,
    COND_EQ,
    COND_NEQ,
    COND_LT,
    COND_LE,
    COND_GE,
    COND_GT,

    /* Condition masks */
    COND_MASK = 0x07,
    COND_UNSIGNED = 1 << 3,
    COND_FLO = 1 << 4,

    /* Unsigned masks */
    COND_EQ_U = COND_EQ | COND_UNSIGNED,
    COND_NEQ_U = COND_NEQ | COND_UNSIGNED,
    COND_LT_U = COND_LT | COND_UNSIGNED,
    COND_GT_U = COND_GT | COND_UNSIGNED,
    COND_LE_U = COND_LE | COND_UNSIGNED,
    COND_GE_U = COND_GE | COND_UNSIGNED,
} CondKind;

typedef struct IRCallInfo
{
    /* Precall */
    uint32_t argnum;    /* Number of arguments */
    uint32_t stacksize; /* Stack space for arguments */
    uint64_t ipregs; /* Living int pregs */
    uint64_t fpregs; /* Living float pregs */
    vec_t(struct RegSave) saves;  /* Caller saves registers */

    /* Call */
    Str* label;
    VReg** args;    /* Arguments */
    uint32_t argtotal;
    uint32_t regargs;   /* Number of register arguments */
    bool export;
    struct Code* fn;
    FrameInfo* fi;  /* Stack slot if return is a small struct */
    uint32_t retsize;    /* Small struct return size, or 0 */
} IRCallInfo;

/* IR flags */
enum
{
    IRF_UNSIGNED = 1 << 0
};

#define irf_unsigned(ir) ((ir)->flag & IRF_UNSIGNED)

typedef struct IR
{
    IrKind kind;
    uint8_t flag;
    VReg* dst;
    VReg* src1;
    VReg* src2;
    union
    {
        CondKind cond;
        struct
        {
            int64_t ofs;
            Str* label;
            bool isfn;
            bool isstr;
            bool isglob;
            bool got;
        } iofs;
        struct
        {
            FrameInfo* fi;
            int64_t ofs;
        } bofs;
        struct
        {
            uint32_t ofs;
        } sofs;
        struct
        {
            struct BB* bb;
            CondKind cond;
        } jmp;
        struct
        {
            struct BB** bbs;
            size_t len;
        } tjmp;
        struct
        {
            uint32_t size;
        } mem;
        struct
        {
            uint32_t idx;   /* Parameter index */
        } arg;
        IRCallInfo* call;
        struct
        {
            bool srcunsigned;
        } cast;
        struct
        {
            struct Inst* inst;
        } asm_;
    };
} IR;

typedef struct IRSpan
{
    uint32_t start;
    uint32_t end;
} IRSpan;

/* Basic blocks */
typedef struct BB
{
    struct BB* next;
    vec_t(struct BB*) frombbs;
    Str* label;
    vec_t(IR*) irs;
    vec_t(IRSpan) irspans;
    int32_t ofs;    /* Basic block code offset */
    vec_t(VReg*) inregs;    /* Input vregs */
    vec_t(VReg*) outregs;   /* Output vregs */
    vec_t(VReg*) assignregs;    /* Assigned vregs */
} BB;

extern const char* const vp_ir_name[];

/* IR_ADD..IR_RSHIFT must map to FOLD_ADD..FOLD_SHR */
VP_STATIC_ASSERT((IR_ADD - FOLD_ADD) == (IR_SUB - FOLD_SUB));
VP_STATIC_ASSERT((IR_ADD - FOLD_ADD) == (IR_MUL - FOLD_MUL));
VP_STATIC_ASSERT((IR_ADD - FOLD_ADD) == (IR_DIV - FOLD_DIV));
VP_STATIC_ASSERT((IR_ADD - FOLD_ADD) == (IR_MOD - FOLD_MOD));
VP_STATIC_ASSERT((IR_ADD - FOLD_ADD) == (IR_BAND - FOLD_BAND));
VP_STATIC_ASSERT((IR_ADD - FOLD_ADD) == (IR_BOR - FOLD_BOR));
VP_STATIC_ASSERT((IR_ADD - FOLD_ADD) == (IR_BXOR - FOLD_BXOR));
VP_STATIC_ASSERT((IR_ADD - FOLD_ADD) == (IR_LSHIFT - FOLD_SHL));
VP_STATIC_ASSERT((IR_ADD - FOLD_ADD) == (IR_RSHIFT - FOLD_SHR));

/* IR_NEG..IR_BNOT must map to FOLD_NEG..FOLD_BNOT */
VP_STATIC_ASSERT((IR_NEG - FOLD_NEG) == (IR_BNOT - FOLD_BNOT));

/* COND_EQ..COND_GT must map to FOLD_EQ..FOLD_GT */
VP_STATIC_ASSERT((COND_EQ - FOLD_EQ) == (COND_NEQ - FOLD_NE));
VP_STATIC_ASSERT((COND_EQ - FOLD_EQ) == (COND_LT - FOLD_LT));
VP_STATIC_ASSERT((COND_EQ - FOLD_EQ) == (COND_LE - FOLD_LE));
VP_STATIC_ASSERT((COND_EQ - FOLD_EQ) == (COND_GE - FOLD_GE));
VP_STATIC_ASSERT((COND_EQ - FOLD_EQ) == (COND_GT - FOLD_GT));

#define fold_fromir(k) ((FoldOp)((k) - IR_ADD))                  /* IR_ADD..IR_RSHIFT */
#define fold_fromir_un(k) ((FoldOp)(FOLD_NEG + ((k) - IR_NEG)))  /* IR_NEG..IR_BNOT */
#define fold_fromcond(c) ((FoldOp)(FOLD_EQ + (((c) & COND_MASK) - COND_EQ)))

/* IR instructions */
IR* vp_ir_bofs(FrameInfo* fi);
IR* vp_ir_iofs(Str* label, bool isfn, bool isstr, bool isglob);
IR* vp_ir_sofs(uint32_t ofs);
IR* vp_ir_mov(VReg* dst, VReg* src, uint8_t irflag);
IR* vp_ir_store(VReg* dst, VReg* src, uint8_t irflag);
IR* vp_ir_load(VReg* src, VRSize vsize, uint8_t vflag, uint8_t irflag);
IR* vp_ir_store_s(VReg* dst, VReg* src);
IR* vp_ir_load_s(VReg* dst, VReg* src, uint8_t irflag);
IR* vp_ir_ret(VReg* src, uint8_t irflag);
IR* vp_ir_cond(VReg* src1, VReg* src2, CondKind cond);
IR* vp_ir_jmp(BB* bb);
void vp_ir_cjmp(VReg* src1, VReg* src2, CondKind cond, BB* bb);
void vp_ir_tjmp(VReg* src1, BB** bbs, size_t len);
IR* vp_ir_pusharg(VReg* src, uint32_t idx);
IR* vp_ir_call(IRCallInfo* ci, VReg* dst, VReg* freg);
IR* vp_ir_cast(VReg* src, bool srcunsigned, VRSize dstsize, uint8_t vflag);
IR* vp_ir_keep(VReg* dst, VReg* src1, VReg* src2);
IR* vp_ir_asm(struct Inst* inst);
VReg* vp_ir_binop(IrKind kind, VReg* src1, VReg* src2, VRSize vsize, uint8_t irflag);
VReg* vp_ir_unary(IrKind kind, VReg* src, VRSize vsize, uint8_t irflag);

/* IR transformations */
uint32_t ir_tmp_fmov(VReg** vp, vec_t(IR*)* irs, uint32_t pos);
void ir_tmp_mov(VReg** vp, vec_t(IR*)* irs, uint32_t pos, uint8_t flag);

/* Frame info */
FrameInfo* vp_frameinfo_new();

/* IR call info */
IRCallInfo* vp_ircallinfo_new(VReg** args, uint32_t argnum, Str* label);

/* Conditions */
CondKind vp_cond_swap(CondKind cond);
CondKind vp_cond_invert(CondKind cond);

/* Basic blocks */
BB* vp_bb_new();
void vp_bb_setcurr(BB* bb);
void vp_bb_detect(vec_t(BB*) bbs);
void vp_bb_analyze(vec_t(BB*) bbs);

Str* vp_bb_label();
Str* vp_str_label();
Str* vp_anon_label();

static VP_AINLINE uint8_t ir_flag(Type* ty)
{
    return ty_isunsigned(ty) ? IRF_UNSIGNED : 0;
}

static VP_AINLINE uint8_t cond_flag(Type* ty)
{
    uint8_t flag = 0;
    if(ty_isunsigned(ty))
        flag = COND_UNSIGNED;
    if(ty_isflo(ty))
        flag |= COND_FLO;
    return flag;
}

#endif