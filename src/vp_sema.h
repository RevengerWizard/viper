/*
** vp_sema.h
** Semantic analyser
*/

#ifndef _VP_SEMA_H
#define _VP_SEMA_H

#include "vp_ast.h"
#include "vp_str.h"
#include "vp_type.h"
#include "vp_fold.h"

/* Operand flags */
enum
{
    OPR_UNTYPED = 1 << 0,    /* Untyped literal */
    OPR_CONST = 1 << 1,     /* Constexpr value */
    OPR_LVAL = 1 << 2,      /* lvalue */
};

#define opr_isuntyped(o) ((o).flags & OPR_UNTYPED)
#define opr_isconst(o)  ((o).flags & OPR_CONST)
#define opr_islval(o)   ((o).flags & OPR_LVAL)

typedef struct Operand
{
    Type* ty;
    Type* convty;
    Val val;
    uint8_t flags;
} Operand;

#define opr_nil ((Operand){})

typedef enum SymKind
{
    SYM_NONE,
    SYM_VAR,
    SYM_LET,
    SYM_FN,
    SYM_DEF,
    SYM_ALIAS,
    SYM_TYPE,
    SYM_ENUM,
    SYM_MODULE,
} SymKind;

typedef enum SymState
{
    SYM_PENDING,
    SYM_PROGRESS,
    SYM_DONE
} SymState;

typedef struct Sym
{
    SymKind kind;
    SymState state;
    struct Module* mod;
    Str* name;
    Decl* decl;
    Type* type;
    Val val;
    bool local;
    bool untyped;
} Sym;

void vp_sema_decls(vec_t(Decl*) decls);
void vp_sema_imports(vec_t(Decl*) decls);
vec_t(Decl*) vp_sema(Str* name);

#endif