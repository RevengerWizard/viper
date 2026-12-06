/*
** vp_ast.h
** Abstract Syntax Tree
*/

#ifndef _VP_AST_H
#define _VP_AST_H

#include "vp_asm.h"
#include "vp_lex.h"
#include "vp_str.h"
#include "vp_type.h"
#include "vp_var.h"
#include "vp_vec.h"
#include "vp_fold.h"

typedef enum TypeSpecKind
{
    SPEC_NONE,
    SPEC_TYPE,
    SPEC_NAME,
    SPEC_FN,
    SPEC_ARRAY,
    SPEC_PTR,
    SPEC_STRUCT,
    SPEC_UNION,
    SPEC_ENUM,
    SPEC_TYPEOF
} TypeSpecKind;

enum
{
    SPEC_CONST = 1 << 0,
    SPEC_NILABLE = 1 << 1
};

typedef struct AggregateItem AggregateItem;
typedef struct EnumItem EnumItem;

typedef struct TypeSpec
{
    TypeSpecKind kind;
    SrcLoc loc;
    uint8_t qual;
    union
    {
        Type* ty;
        struct
        {
            vec_t(Str*) names;
        };
        struct TypeSpec* ptr;
        struct Expr* expr;
        struct
        {
            struct TypeSpec* base;
            struct Expr* expr; /* Number of array elements */
        } arr;
        struct
        {
            vec_t(struct TypeSpec*) args;
            struct TypeSpec* ret;
        } fn;
        vec_t(AggregateItem) items;
        struct
        {
            struct TypeSpec* spec;
            vec_t(EnumItem) items;
        } enm;
    };
} TypeSpec;

typedef enum ExprKind
{
    /* Literals */
    EX_UNDEFINED,
    EX_TRUE,
    EX_FALSE,
    EX_NIL,
    EX_CHAR,
    EX_UINTT,
    EX_INT,
    EX_UINT,
    EX_NUM,
    EX_FLO,
    EX_STR,
    EX_NAME,
    EX_COMPLIT, /* Compound literals */
    /* Binary operators */
    EX_BINOP,
    EX_ADD = EX_BINOP,
    EX_SUB,
    EX_MUL,
    EX_DIV,
    EX_MOD,
    EX_BAND,
    EX_BOR,
    EX_BXOR,
    EX_LSHIFT,
    EX_RSHIFT,
    EX_EQ,
    EX_NOTEQ,
    EX_LT,
    EX_LE,
    EX_GE,
    EX_GT,
    EX_AND,
    EX_OR,
    EX_TERNARY,
    /* Unary operators */
    EX_UNARY,
    EX_NEG = EX_UNARY,
    EX_BNOT,
    EX_NOT,
    EX_REF,     /* &x */
    EX_DEREF,   /* *x */
    EX_PREINC,  /* ++x */
    EX_PREDEC,  /* --x */
    EX_POSTINC, /* x++ */
    EX_POSTDEC, /* x-- */
    EX_SIZEOF,
    EX_ALIGNOF,
    EX_OFFSETOF,
    EX_CAST,
    EX_INTCAST,
    EX_FLOATCAST,
    EX_PTRCAST,
    EX_BITCAST,
    EX_CALL,
    EX_IDX,
    EX_FIELD,
    EX_ACCESS,
    EX_ACCESS_TYPE,
    EX__MAX
} ExprKind;

typedef enum FieldKind
{
    FIELD_DEFAULT,
    FIELD_NAME,
    FIELD_IDX
} FieldKind;

typedef struct Field
{
    FieldKind kind;
    SrcLoc loc;
    struct Expr* init;
    union
    {
        Str* name;
        struct Expr* idx;
    };
} Field;

typedef struct Expr
{
    ExprKind kind;
    SrcLoc loc;
    Type* ty;
    union
    {
        bool b;
        uint64_t u;
        int64_t i;
        double n;
        float f;
        Str* str;
        struct Expr* unary;
        TypeSpec* spec;
        struct
        {
            Str* name;
            VarInfo* vi;
        };
        struct
        {
            uint64_t u;
            NumMod mod;
        } uintt;
        struct
        {
            struct Expr* lhs;
            struct Expr* rhs;
        } binop;
        struct
        {
            struct Expr* cond;
            struct Expr* then;
            struct Expr* els;
        } ternary;
        struct
        {
            TypeSpec* spec;
            vec_t(Field) fields;
        } comp;
        struct
        {
            struct Expr* expr;
            vec_t(struct Expr*) args;
        } call;
        struct
        {
            struct Expr* expr;
            struct Expr* index;
        } idx;
        struct
        {
            struct Expr* expr;
            Str* name;
        } field;
        struct
        {
            uint64_t val;
            struct Expr* expr;
            Str* name;
        } access;
        struct
        {
            Type* ty;
            Str* name;
        } accessty;
        struct
        {
            TypeSpec* spec;
            struct Expr* expr;
        } cast;
        struct
        {
            TypeSpec* spec;
            vec_t(Str*) names;
        } ofst;
    };
} Expr;

static VP_AINLINE bool expr_islit(Expr* e)
{
    return e->kind == EX_FALSE || e->kind == EX_TRUE || e->kind == EX_NIL || e->kind == EX_CHAR || e->kind == EX_INT || e->kind == EX_NUM || e->kind == EX_NUM || e->kind == EX_FLO;
}

static VP_AINLINE bool expr_iscast(Expr* e)
{
    return e->kind >= EX_CAST && e->kind <= EX_BITCAST;
}

typedef enum StmtKind
{
    ST_ASSIGN,
    ST_ADD_ASSIGN,
    ST_SUB_ASSIGN,
    ST_MUL_ASSIGN,
    ST_DIV_ASSIGN,
    ST_MOD_ASSIGN,
    ST_BAND_ASSIGN,
    ST_BOR_ASSIGN,
    ST_BXOR_ASSIGN,
    ST_LSHIFT_ASSIGN,
    ST_RSHIFT_ASSIGN,
    ST_EXPR,
    ST_DECL,
    ST_BLOCK,
    ST_RETURN,
    ST_BREAK,
    ST_CONTINUE,
    ST_IF,
    ST_FOR,
    ST_DO_WHILE,
    ST_WHILE,
    ST_SWITCH,
    ST_ASM
} StmtKind;

typedef struct SwitchCase
{
    SrcLoc loc;
    Expr* e;
    struct Stmt* body;
    struct BB* bb;
    int64_t val;
} SwitchCase;

typedef struct Stmt
{
    StmtKind kind;
    SrcLoc loc;
    union
    {
        Expr* expr;
        struct
        {
            Expr* lhs;
            Expr* rhs;
        };
        struct Decl* decl;
        vec_t(struct Stmt*) block;
        struct
        {
            Expr* cond;
            struct Stmt* tblock;   /* Then block */
            struct Stmt* fblock;   /* Else block */
        } ifst;
        struct
        {
            struct Stmt* init;
            Expr* cond;
            struct Stmt* next;
            struct Stmt* body;
        } forst;
        struct
        {
            Expr* cond;
            struct Stmt* body;
        } whst;
        struct
        {
            Expr* cond;
            vec_t(SwitchCase) cases;
            struct BB* endbb;
        } swst;
        struct
        {
            vec_t(Inst*) insts;
        } asm_;
    };
} Stmt;

typedef struct Param
{
    SrcLoc loc;
    Str* name;
    TypeSpec* spec;
} Param;

typedef enum AggregateItemKind
{
    AGR_ITEM_NONE,
    AGR_ITEM_FIELD,
    AGR_ITEM_SUB
} AggregateItemKind;

struct AggregateItem
{
    AggregateItemKind kind;
    SrcLoc loc;
    union
    {
        struct
        {
            vec_t(Str)* names;
            TypeSpec* type;
        };
        struct Aggregate* sub;
    };
};

typedef enum AggregateKind
{
    AGR_NONE,
    AGR_STRUCT,
    AGR_UNION
} AggregateKind;

typedef struct Aggregate
{
    AggregateKind kind;
    SrcLoc loc;
    vec_t(AggregateItem) items;
} Aggregate;

struct EnumItem
{
    SrcLoc loc;
    Str* name;
    Expr* init;
    Type* ty;
    uint64_t val;
};

typedef struct NoteArg
{
    SrcLoc loc;
    Expr* e;
} NoteArg;

typedef struct Note
{
    SrcLoc loc;
    Str* name;
    vec_t(NoteArg) args;
} Note;

typedef struct AttrArg
{
    SrcLoc loc;
    Expr* e;
} AttrArg;

typedef struct Attr
{
    SrcLoc loc;
    Str* name;
    vec_t(AttrArg) args;
} Attr;

typedef struct ImportItem
{
    SrcLoc loc;
    Str* name;  /* Imported name */
    Str* alias; /* Optional alias */
} ImportItem;

typedef enum DeclKind
{
    DECL_VAR,
    DECL_LET,
    DECL_DEF,
    DECL_FN,
    DECL_TYPE,
    DECL_ALIAS,
    DECL_STRUCT,
    DECL_UNION,
    DECL_ENUM,
    DECL_NOTE,
    DECL_IMPORT,
} DeclKind;

enum
{
    DECL_FLAG_PUB = 1 << 0, /* Public declaration */
    DECL_FLAG_EMPTY = 1 << 1,   /* Body-less declaration */
};

#define declflag_pub(d) ((d)->flags & DECL_FLAG_PUB)
#define declflag_empty(d) ((d)->flags & DECL_FLAG_EMPTY)

typedef struct Decl
{
    DeclKind kind;
    SrcLoc loc;
    Str* name;
    uint32_t flags;
    union
    {
        Note note;
        struct
        {
            TypeSpec* spec;
        } ts;
        struct
        {
            uint32_t flags;
            vec_t(Attr) attrs;
            Type* rett;
            TypeSpec* ret;
            Param* params;
            Stmt* body;
            vec_t(Scope)* scopes;
            VarInfo* vi;
        } fn;
        struct
        {
            TypeSpec* spec;
            Expr* expr;
        } def;
        struct
        {
            TypeSpec* spec;
            Expr* expr;
            VarInfo* vi;
        } var;
        Aggregate* agr;
        struct
        {
            TypeSpec* spec;
            vec_t(EnumItem) items;
        } enm;
        struct
        {
            Str* alias;
            vec_t(ImportItem) items;
            bool wildcard;
        } imp;
    };
} Decl;

#define ast_binname(i) (vp_ast_binop[(i) - EX_BINOP])
#define ast_assignname(i) (vp_ast_assign[(i) - ST_ASSIGN])
#define ast_unaryname(i) (vp_ast_unary[(i) - EX_UNARY])

extern const char* const vp_ast_binop[];
extern const char* const vp_ast_assign[];
extern const char* const vp_ast_unary[];

/* EX_ADD..EX_RSHIFT must map to IR_ADD..IR_RSHIFT */
VP_STATIC_ASSERT(EX_ADD == EX_BINOP);
VP_STATIC_ASSERT((IR_ADD - EX_ADD) == (IR_SUB - EX_SUB));
VP_STATIC_ASSERT((IR_ADD - EX_ADD) == (IR_MUL - EX_MUL));
VP_STATIC_ASSERT((IR_ADD - EX_ADD) == (IR_DIV - EX_DIV));
VP_STATIC_ASSERT((IR_ADD - EX_ADD) == (IR_MOD - EX_MOD));
VP_STATIC_ASSERT((IR_ADD - EX_ADD) == (IR_BAND - EX_BAND));
VP_STATIC_ASSERT((IR_ADD - EX_ADD) == (IR_BOR - EX_BOR));
VP_STATIC_ASSERT((IR_ADD - EX_ADD) == (IR_BXOR - EX_BXOR));
VP_STATIC_ASSERT((IR_ADD - EX_ADD) == (IR_LSHIFT - EX_LSHIFT));
VP_STATIC_ASSERT((IR_ADD - EX_ADD) == (IR_RSHIFT - EX_RSHIFT));

/* EX_EQ..EX_GT must map to COND_EQ..COND_GT */
VP_STATIC_ASSERT((COND_EQ - EX_EQ) == (COND_NEQ - EX_NOTEQ));
VP_STATIC_ASSERT((COND_EQ - EX_EQ) == (COND_LT - EX_LT));
VP_STATIC_ASSERT((COND_EQ - EX_EQ) == (COND_LE - EX_LE));
VP_STATIC_ASSERT((COND_EQ - EX_EQ) == (COND_GE - EX_GE));
VP_STATIC_ASSERT((COND_EQ - EX_EQ) == (COND_GT - EX_GT));

/* EX_NEG..EX_BNOT must map to IR_NEG..IR_BNOT */
VP_STATIC_ASSERT(EX_NEG == EX_UNARY);
VP_STATIC_ASSERT((IR_NEG - EX_NEG) == (IR_BNOT - EX_BNOT));

/* EX_ADD..EX_OR must map to FOLD_ADD..FOLD_LOR */
VP_STATIC_ASSERT(FOLD_ADD == 0);
VP_STATIC_ASSERT((EX_ADD - FOLD_ADD) == (EX_SUB - FOLD_SUB));
VP_STATIC_ASSERT((EX_ADD - FOLD_ADD) == (EX_MUL - FOLD_MUL));
VP_STATIC_ASSERT((EX_ADD - FOLD_ADD) == (EX_DIV - FOLD_DIV));
VP_STATIC_ASSERT((EX_ADD - FOLD_ADD) == (EX_MOD - FOLD_MOD));
VP_STATIC_ASSERT((EX_ADD - FOLD_ADD) == (EX_BAND - FOLD_BAND));
VP_STATIC_ASSERT((EX_ADD - FOLD_ADD) == (EX_BOR - FOLD_BOR));
VP_STATIC_ASSERT((EX_ADD - FOLD_ADD) == (EX_BXOR - FOLD_BXOR));
VP_STATIC_ASSERT((EX_ADD - FOLD_ADD) == (EX_LSHIFT - FOLD_SHL));
VP_STATIC_ASSERT((EX_ADD - FOLD_ADD) == (EX_RSHIFT - FOLD_SHR));
VP_STATIC_ASSERT((EX_ADD - FOLD_ADD) == (EX_EQ - FOLD_EQ));
VP_STATIC_ASSERT((EX_ADD - FOLD_ADD) == (EX_NOTEQ - FOLD_NE));
VP_STATIC_ASSERT((EX_ADD - FOLD_ADD) == (EX_LT - FOLD_LT));
VP_STATIC_ASSERT((EX_ADD - FOLD_ADD) == (EX_LE - FOLD_LE));
VP_STATIC_ASSERT((EX_ADD - FOLD_ADD) == (EX_GE - FOLD_GE));
VP_STATIC_ASSERT((EX_ADD - FOLD_ADD) == (EX_GT - FOLD_GT));
VP_STATIC_ASSERT((EX_ADD - FOLD_ADD) == (EX_AND - FOLD_LAND));
VP_STATIC_ASSERT((EX_ADD - FOLD_ADD) == (EX_OR - FOLD_LOR));

/* EX_NEG..EX_NOT must map to FOLD_NEG..FOLD_LNOT */
VP_STATIC_ASSERT((EX_NEG - FOLD_NEG) == (EX_BNOT - FOLD_BNOT));
VP_STATIC_ASSERT((EX_NEG - FOLD_NEG) == (EX_NOT - FOLD_LNOT));

#define fold_fromex(k) ((FoldOp)((k) - EX_ADD))                 /* EX_ADD..EX_OR */
#define fold_fromex_un(k) ((FoldOp)(FOLD_NEG + ((k) - EX_NEG))) /* EX_NEG..EX_NOT */

/* Expressions */
Expr* vp_expr_binop(SrcLoc loc, ExprKind kind, Expr* lhs, Expr* rhs);
Expr* vp_expr_unary(SrcLoc loc, ExprKind kind, Expr* expr);
Expr* vp_expr_undefined(SrcLoc loc);
Expr* vp_expr_false(SrcLoc loc);
Expr* vp_expr_true(SrcLoc loc);
Expr* vp_expr_nil(SrcLoc loc);
Expr* vp_expr_clit(SrcLoc loc, int64_t c);
Expr* vp_expr_ilit(SrcLoc loc, int64_t i);
Expr* vp_expr_ulitt(SrcLoc loc, uint64_t u, NumMod mod);
Expr* vp_expr_ulit(SrcLoc loc, uint64_t u);
Expr* vp_expr_nlit(SrcLoc loc, double n);
Expr* vp_expr_flit(SrcLoc loc, float f);
Expr* vp_expr_str(SrcLoc loc, Str* str);
Expr* vp_expr_name(SrcLoc loc, Str* name);
Expr* vp_expr_comp(SrcLoc loc, TypeSpec* spec, Field* fields);
Expr* vp_expr_call(SrcLoc loc, Expr* e, vec_t(Expr*) args);
Expr* vp_expr_idx(SrcLoc loc, Expr* e, Expr* idx);
Expr* vp_expr_field(SrcLoc loc, Expr* e, Str* name);
Expr* vp_expr_access(SrcLoc loc, Expr* e, Str* name);
Expr* vp_expr_access_type(SrcLoc loc, Str* name, Type* ty);
Expr* vp_expr_cast(SrcLoc loc, ExprKind kind, TypeSpec* spec, Expr* e);
Expr* vp_expr_sizeof(SrcLoc loc, TypeSpec* spec);
Expr* vp_expr_alignof(SrcLoc loc, TypeSpec* spec);
Expr* vp_expr_offsetof(SrcLoc loc, TypeSpec* spec, vec_t(Str*) names);
Expr* vp_expr_ternary(SrcLoc loc, Expr* cond, Expr* then, Expr* els);

/* Statements */
Stmt* vp_stmt_assign(SrcLoc loc, StmtKind kind, Expr* lhs, Expr* rhs);
Stmt* vp_stmt_expr(SrcLoc loc, Expr* e);
Stmt* vp_stmt_decl(SrcLoc loc, Decl* d);
Stmt* vp_stmt_block(SrcLoc loc, vec_t(Stmt*) block);
Stmt* vp_stmt_return(SrcLoc loc, Expr* e);
Stmt* vp_stmt_break(SrcLoc loc, StmtKind kind);
Stmt* vp_stmt_if(SrcLoc loc, Expr* cond, Stmt* tblock, Stmt* fblock);
Stmt* vp_stmt_for(SrcLoc loc, Stmt* init, Expr* cond, Stmt* next, Stmt* body);
Stmt* vp_stmt_dowhile(SrcLoc loc, Expr* cond, Stmt* body);
Stmt* vp_stmt_while(SrcLoc loc, Expr* cond, Stmt* body);
Stmt* vp_stmt_switch(SrcLoc loc, Expr* e, vec_t(SwitchCase) cases);
Stmt* vp_stmt_asm(SrcLoc loc, vec_t(Inst*) insts);

/* Declarations */
Decl* vp_decl_fn(SrcLoc loc, uint32_t flags, uint32_t fnflags, vec_t(Attr) attrs, TypeSpec* ret, Str* name, vec_t(Param) params, Stmt* body);
Decl* vp_decl_var(SrcLoc loc, DeclKind kind, uint32_t flags, Str* name, TypeSpec* spec, Expr* e);
Decl* vp_decl_def(SrcLoc loc, uint32_t flags, Str* name, TypeSpec* spec, Expr* e);
Decl* vp_decl_type(SrcLoc loc, uint32_t flags, Str* name, TypeSpec* spec);
Decl* vp_decl_alias(SrcLoc loc, uint32_t flags, Str* name, TypeSpec* spec);
Decl* vp_decl_aggr(SrcLoc loc, DeclKind kind, uint32_t flags, Str* name, Aggregate* agr);
Decl* vp_decl_note(SrcLoc loc, Note note);
Decl* vp_decl_enum(SrcLoc loc, uint32_t flags, Str* name, TypeSpec* spec, vec_t(EnumItem) items);
Decl* vp_decl_import(SrcLoc loc, Str* name, Str* alias);
Decl* vp_decl_from(SrcLoc loc, Str* name, vec_t(ImportItem) items, bool wildcard);

Aggregate* vp_aggr_new(SrcLoc loc, AggregateKind kind, AggregateItem* items);

/* Type specs */
TypeSpec* vp_typespec_name(SrcLoc loc, vec_t(Str*) names);
TypeSpec* vp_typespec_type(SrcLoc loc, Type* ty);
TypeSpec* vp_typespec_ptr(SrcLoc loc, TypeSpec* base);
TypeSpec* vp_typespec_arr(SrcLoc loc, TypeSpec* base, Expr* e);
TypeSpec* vp_typespec_fn(SrcLoc loc, TypeSpec* ret, vec_t(TypeSpec*) args);
TypeSpec* vp_typespec_typeof(SrcLoc loc, Expr* e);
TypeSpec* vp_typespec_aggr(SrcLoc loc, TypeSpecKind kind, vec_t(AggregateItem) items);
TypeSpec* vp_typespec_enum(SrcLoc loc, TypeSpec* spec, vec_t(EnumItem) items);

#endif