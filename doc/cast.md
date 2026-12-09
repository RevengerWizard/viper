# Cast Rules

## Terminology

Expression
- a syntactic construct that yields a value or designates a storage location

Operand
- a sub-expression to which an operator is applied

Type, typed
- every expression has either a type or, if it is an untyped value, a kind (see Section 5)
- an expression is typed when it has a type

Untyped value
- a compile-time constant that has a kind and an exact value, but no type; it acquires a type by fitting or by defaulting (Rules UT4, UT5)

Kind
- the class of an untyped value: boolean, integer, char, size, or floating (Rule UT2)

Default type
- the type an untyped value takes when no other type is available; it is determined by its kind

Constant expression
- an expression whose value is known at compile time: literals, `def` constants, enum constants, `sizeof`, `alignof`, `offsetof`, and operators or casts applied only to constant expressions

Underlying type
- for `alias X = T`, the underlying type of `X` is the underlying type of `T`
- for `type X = T`, the underlying type of `X` is the underlying type of `T`, but `X` remains a distinct type
- for every other type, the underlying type is the type itself

Representable
- an integer value is representable in an integer type if it lies within the range of that type
- an integer value is representable in a floating type if it converts without rounding
- a floating value is representable in a floating type if its magnitude is within the finite range of that type; rounding to the nearest value is allowed

Context
- the syntactic position of an expression, together with the expected type that position provides, if any
- "no context" means the position provides no expected type

Expected type
- the type that the surrounding construct wants from an expression (Rule X1)
- it is a hint used to resolve untyped values; it never converts a typed expression

Self-determined
- an expression is self-determined when it is analyzed with no expected type; its type depends only on its own operands
- "evaluated in its own type" means self-determined, with no promotion to a wider type

Transparent node
- a node that passes its expected type down to its operands (Rule X1)

Fitting
- giving an untyped value a type by checking that its value is representable in the target type (Rule UT4)
- fitting is not a conversion: it never wraps, truncates, or rounds an integer

Defaulting
- giving an untyped value the default type of its kind where no context applies (Rule UT5)

Implicit conversion
- a conversion applied automatically between typed values; lossless only (Section 11)

Explicit conversion
- a conversion written with `cast`, `intcast`, `floatcast`, `bitcast`, or `ptrcast` (Section 12)

Widening
- an implicit conversion in which every value of the source type is representable in the target type

Wrap-around
- integer arithmetic that discards bits beyond the width of the type; the result is the value modulo 2^N

lvalue
- an expression that designates a storage location: a variable, a dereference `*p`, a subscript `a[i]` of an array lvalue or a pointer, a field `s.f` of an lvalue, or a field `p.f` through a pointer
- an lvalue can have its address taken (`&`) and, unless its type is `const`, can be assigned to
- reading an lvalue produces an rvalue of the same type

rvalue
- an expression that is not an lvalue: a literal, an untyped value, the result of an operator, a call, a cast, `nil`, `&x`
- an rvalue has no address and cannot be assigned to

Scalar, incomplete, platform integer
- see Section 1

## Core principles

1. Type safety: prevent accidental data loss or misinterpretation

2. Context is a hint, not an order: the expected type flows down only through transparent nodes (Rule X1), and never changes the type of a typed expression

3. Untyped values adapt, typed values do not: literals, constants, and `sizeof` take the type their context asks for, if the value is representable; once typed, a value follows the strict conversion rules

4. Explicit conversion: require explicit casts for potentially unsafe conversions between typed values

5. No hidden conversions: no truthiness conversions, no array-to-pointer decay, no mixed-signedness promotion

6. Consistency: provide predictable type conversion behavior

## Formal Type System Rules

### 1. Type Categories

- boolean types: `bool`
- integer types: `int8`, `uint8`, `int16`, `uint16`, `int32`, `uint32`, `int64`, `uint64`
- platform integer types: `usize`, `isize`; their width is the pointer width of the target, between 32 and 64 bits; no implicit conversion may depend on the actual width
- floating types: `float32`, `float64`
- numeric types: integer and floating types
- pointer types: any type of the form `T*`
- array types: any type of the form `T[N]` or `T[]`
- struct types: any user-defined `struct`
- union types: any user-defined `union`
- function types: any function pointer type
- scalar types: boolean, integer, floating, and pointer types
- incomplete types: struct or union types that have been declared but not defined
- untyped kinds: untyped boolean, integer, char, size, floating (Section 5); these are not types, and no variable can have one

### 2. Type Definition

Rule D1: `alias X = T`
- creates a transparent name for type `T`
- `X` and `T` are interchangeable in all contexts
- no cast is required between `X` and `T`

Rule D2: `type X = T`
- creates a distinct new type `X` based on the underlying representation of `T`
- `X` and `T` are not compatible
- an explicit `cast` is required to convert between typed values of `X` and `T`
- untyped values fit `X` as they fit its underlying type (Rule UT4)

### 3. Type Qualifiers

Rule Q1: `const`
- a type qualifier that can be applied to any type `T`
- is idempotent: applying `const` to an already `const` type yields no changes
- propagates through pointer dereference: `const T*` points to constant data (dereferencing yields `const T`)

### 4. Type Operators

Rule K1: `typeof(expr)`
- returns the type of the expression `expr`
- evaluation of `expr` occurs only at compile-time for type resolution
- if `expr` is an untyped value, it takes its default type (Rule UT5)

Rule K2: `sizeof(T)`
- returns the size of type `T` in bytes
- the result is an untyped size constant (Rule L6)

Rule K3: `alignof(T)`
- returns the alignment requirement of type `T` in bytes
- the result is an untyped size constant (Rule L6)

Rule K4: `offsetof(T, member)`
- returns the offset in bytes of member within struct `T`
- the result is an untyped size constant (Rule L6)

### 5. Untyped Values and Literals

Rule UT1: untyped values
- an untyped value is an rvalue with a kind and an exact value, but no type
- sources of untyped values:
    * unsuffixed numeric literals (L1, L2)
    * char literals (L4)
    * `true` and `false` (L7)
    * `sizeof`, `alignof`, `offsetof` (L6)
    * `def` constants declared without a type (UT6)
    * constant expressions whose operands are all untyped (UT3)
- no variable, parameter, field, or return value can have an untyped kind
- an untyped value acquires a type exactly once, by fitting (UT4) or by defaulting (UT5)
- every use of an untyped constant is resolved independently of other uses

Rule UT2: kinds
- the kinds are: boolean, integer, char, size, floating
- kinds integer, char, size, and floating are numeric kinds; they are ordered: integer < char < size < floating
- integer, char, and size are the integer-like kinds; they fit the same types and differ only in their default type
- the boolean kind does not mix with numeric kinds
- default types:
    * boolean: `bool`
    * integer: `int32`
    * char: `uint8`
    * size: `usize`
    * floating: `float64`

Rule UT3: constant expressions of untyped operands
- an operator applied only to untyped operands produces an untyped value, evaluated at compile time
- integer and char values are evaluated exactly, without overflow or wrap-around; floating values are evaluated with at least `float64` precision
- the result kind of an arithmetic or bitwise operator is the higher kind of the two operands
- `/` on two integer-like operands truncates toward zero; `%` takes the sign of the dividend
- `%`, `&`, `|`, `^`, `<<`, `>>`, `~` require integer-like operands
- `<<` and `>>` give the kind of the left operand; a negative shift count is an error
- comparison operators on untyped numeric operands produce an untyped boolean
- `and`, `or`, `!`, `not`, `==`, `!=` on untyped boolean operands produce an untyped boolean
- unary `-` keeps the kind of its operand
- division or modulo by constant zero is an error
- mixing a boolean kind with a numeric kind is an error
- an operator with at least one typed operand does not produce an untyped value: the untyped operand is fitted to the type of the typed operand (Rule X1)

Rule UT4: fitting
- fitting an untyped value `v` to a type `T` uses the underlying type of `T`
- integer-like kind (integer, char, size):
    * to an integer or platform integer type, if `v` is representable
    * to a floating type, if `v` is representable (exactly)
- floating kind:
    * to a floating type, if the magnitude of `v` is in range; the value is rounded to the nearest representable value
    * never to an integer type, even if `v` is integral (`var x : int32 = 1.0` is an error)
- boolean kind:
    * to `bool`
- no untyped value fits a pointer, array, struct, union, function, or enum type
- if `v` is not representable in `T`, it is an error; there is no wrap-around and no truncation
- the result is a typed rvalue of type `T`

Rule UT5: defaulting
- an untyped value takes the default type of its kind (Rule UT2) in the positions where no expected type exists:
    * `var x = expr` (Rule A1)
    * a variadic argument (`args : ...`)
    * the operand of `typeof`, `sizeof(expr)`, `alignof(expr)`
    * the argument of `intcast`, `floatcast`, `bitcast` (Rule S5)
    * a `cast` argument that cannot be fitted to its target (Rule S5)
- if the value is not representable in its default type, it is an error; there is no automatic promotion to a wider type (`var x = 3000000000` is an error; use a suffix or a type)
- constant contexts consume an untyped value directly without defaulting: an array length requires a non-negative integer-like value; a `case` label is fitted to the type of its subject

Rule UT6: `def` declarations
- `def D : T = expr` declares a typed constant: `expr` has expected type `T`, `D` has type `T`, and all strict conversion rules apply
- `def D = expr` requires `expr` to be a constant expression
    * if `expr` is untyped, `D` is an untyped constant with the same kind and value; no default is applied at the declaration
    * if `expr` is typed, `D` is a typed constant of that type
- `D` is an rvalue
- `def N = 300` is always valid; `var a : uint8 = N` is an error at that use, while `var b : int32 = N` is valid

Rule L1: integer literals
- an unsuffixed integer literal is an untyped integer
- a suffixed integer literal is typed with the suffix type, and ignores the context (Rule LO3)

Rule L2: floating-point literals
- an unsuffixed floating literal is an untyped floating
- a suffixed floating literal is typed with the suffix type, and ignores the context

Rule L3: string literals
- a string literal always has type `const uint8*`; it is not an untyped value

Rule L4: char literals
- a char literal is an untyped char; its default type is `uint8`
- a char literal fits any type that an untyped integer fits, subject to representability
- mixing with other integer-like kinds follows the kind order (Rule UT2): `'a' + 1` is a char, `'a' + sizeof(T)` is a size

Rule L5: `nil` literal
- `nil` has no intrinsic type; it is not an untyped value of any kind
- `nil` is implicitly convertible to any pointer type, including `void*`
- `var x = nil` is an error

Rule L6: builtin operator results
- the result of `sizeof`, `alignof`, and `offsetof` is an untyped size; its default type is `usize`
- it fits any integer or floating type that can represent it, not only `usize`
- arithmetic with an integer or char operand stays a size: `sizeof(T) * 2` has default type `usize`
- the result of `typeof` is a compile-time type value and is not a runtime expression

Rule L7: boolean literals
- `true` and `false` are untyped booleans

### 6. Literal Type Overflow

Rule LO1: integer overflow checking
- an error is raised if a suffixed integer literal exceeds the range of its suffix type
- an error is raised if an untyped integer-like value does not fit the type it resolves to (UT4, UT5)
- valid suffixes: `u8` `i8` `u16` `i16` `u32` `i32` `u64` `i64` `uz` (`usize`) `iz` (`isize`)

Rule LO2: floating-point literal overflow checking
- an error is raised if a floating literal exceeds the range of its resolved type
- valid suffixes: `f32` `f64`

Rule LO3: suffixed literals in context
- if a literal has an explicit suffix, it is typed and ignores the expected type entirely
- the suffixed type must still be compatible with the expression it participates in

### 7. Aggregate and Array Initialization

Rule G1: aggregate context propagation
- in a declaration `var x : T = { ... }`, the type `T` propagates to all members of the initializer list
- for array types `U[N]`, every element in the initializer list has expected type `U`
- for `struct`/`union` types, each field in the initializer list has the type defined in the struct/union schema as expected type
- context propagation is recursive: it applies to nested arrays and nested aggregate initializations
- each element is then subject to Rule X1 with its member type as the expected type

### 8. Incomplete Type Handling

Rule I1: valid usage of incomplete types
- pointers to incomplete types (`T*` where `T` is incomplete) are valid types and can be declared, passed to functions, or returned

Rule I2: restricted usage of incomplete types
- dereferencing a pointer to an incomplete type is forbidden
- incomplete types cannot be used as operands in any operation (arithmetic, comparison, logical, etc.)
- incomplete types cannot be used in `sizeof` or `alignof` operations
- variables cannot be declared with an incomplete type (except as pointers)
- pointer arithmetic and subscripting on pointers to incomplete types is forbidden (the element size is unknown)

### 9. Context Propagation

Rule X1: expected type
- an expected type `T` is provided by: a declaration `var x : T = expr`, an assignment `x = expr`, a `return` in a function returning `T`, a call argument (the parameter type), an aggregate member (Rule G1)
- the expected type is a hint. It is used to fit untyped values. A typed expression is never changed by it; it is checked against `T` by the implicit conversion rules (Section 11)
- the expected type flows down only through transparent nodes:
    * parenthesized expressions
    * both branches of a ternary (never its condition)
    * untyped values
    * operands of `+` `-` `*` `/` `%` `&` `|` `^` when `T` is a numeric type
    * the operand of unary `-` `~` when `T` is a numeric type
    * the left operand of `<<` `>>` when `T` is an integer type
- the expected type never flows into:
    * operands of comparisons (`==` `!=` `<` `>` `<=` `>=`)
    * operands of `and` `or` `!` `not`
    * the right operand (shift count) of `<<` `>>`
    * the integer operand of pointer arithmetic
    * a subscript index, or the dereferenced operand
    * the operand of `&` (address-of)
    * the argument of any cast, `sizeof`, `alignof`, `offsetof`, `typeof`
- sibling rule: in a binary operator other than a shift, when one operand is typed with a numeric or boolean type, that type is the expected type of the other operand. This takes priority over any expected type received from outside, and it applies to comparisons
- the sibling rule does not apply when the typed operand is a pointer (pointer arithmetic, Rule E1-PTR)
- a ternary is never untyped: its branches are resolved together, to the expected type if there is one, otherwise to the default type of the higher kind
- when `T` is `bool`, the expected type reaches no sub-expression except an untyped boolean: every `bool`-producing operator is non-transparent, and an expression that is not already `bool` is an error
- a non-transparent node analyzes its operands as self-determined, using its own rules
- an expression made only of untyped operands is folded first (UT3) and then fitted as a single value, so `var x : uint8 = 200 + 100 - 100` is valid
- a non-constant shift `u << n` with untyped `u`: `u` takes the expected type, otherwise its default type

Rule E1-C (binary numeric operators with an expected type): for operations `+` `-` `*` `/` `%` `&` `|` `^` `<<` `>>`
- when `T` is a numeric type, untyped operands are fitted to `T`, unless the sibling rule gives them a type first
- the result type is the type of the operands after implicit conversion, which is then checked against `T`
- when `T` is a pointer type and `expr` is `ptr ± int`:
    * the expected type applies only to the pointer operand
    * the integer operand is self-determined (see Rule E1-PTR)

Rule E2-C (comparison operators with an expected type): for operations `==` `!=` `<` `>` `<=` `>=`
- the expected type does not affect the operands; the result is always `bool` (untyped boolean if both operands are untyped)
- an untyped operand adopts the type of the other operand (sibling rule), never the expected type
- if both operands are untyped, the comparison is a constant (UT3)

Rule E3-C (logical operators with an expected type): for operations `and` `or`
- see Rule E3; the expected type is not propagated

Rule E4-C (unary operators with an expected type): for operations `-` `~`
- when `T` is numeric, the operand receives `T` as expected type (Rule X1)

### 10. Expression Type Resolution

Rule E1 (binary numeric operators): for operations `+` `-` `*` `/` `%` `&` `|` `^` `<<` `>>`
- for `+`:
    * for numeric types: both operands must have the same type after applying implicit conversion rules
    * for pointer types: allowed as `ptr + int` or `int + ptr`, resulting in a pointer of the same type as the original pointer (see Rule E1-PTR)
    * `ptr + ptr` is forbidden
    * arithmetic on `void*` is forbidden (use `uint8*` for byte arithmetic)
    * arithmetic on `nil` is forbidden
    * arithmetic on function types is forbidden

- for `-`:
    * for numeric types: both operands must have the same type after applying implicit conversion rules
    * for pointer types: allowed as `ptr - int`, resulting in a pointer of the same type as the original pointer (see Rule E1-PTR)
    * for pointer types: allowed as `ptr - ptr` where both pointers have the same pointee type (ignoring top-level `const`), resulting in `isize` representing the signed difference in elements
    * `int - ptr` is forbidden
    * arithmetic on `void*` is forbidden
    * arithmetic on `nil` is forbidden
    * arithmetic on function types is forbidden

- for `*` `/`:
    * only valid for numeric types; both operands must have the same type after applying implicit conversion rules

- for `%`:
    * only valid for integer types; both operands must have the same type after applying implicit conversion rules
    * not defined for floating types

- for `&` `|` `^`:
    * only valid for integer types; both operands must have the same type after applying implicit conversion rules

- for `<<` `>>`:
    * only valid for integer types
    * the result type is the type of the left operand
    * the right operand is self-determined and may be any integer type; it is not converted to the left operand type
    * a constant shift count that is negative or not less than the bit width of the left operand is an error

- an untyped operand is fitted to the type of the typed operand (Rule X1); if it is not representable, it is an error
- typed operands of different types are unified by Rule C14; if neither type converts to the other, it is an error and an explicit cast is required
- the operation is performed in the unified type; there is no promotion beyond it. `a + b` with two `uint32` operands wraps at 32 bits

Rule E1-PTR (pointer arithmetic integer operand):
- applies to the integer operand in `ptr + int`, `int + ptr`, `ptr - int`
- the operand is self-determined. The pointer type is never used as context for it. This holds for arbitrarily complex operands such as `p + y * x`
- any typed integer type is accepted
- the operand is evaluated in its own type first, then widened: a signed type is sign-extended to `isize`, an unsigned type is zero-extended to `usize`
- an integer type wider than the target pointer width (for example `int64` or `uint64` on a 32-bit target) is an error; an explicit cast is required
- an untyped integer-like operand is fitted to `isize`; an untyped floating operand is an error
- the element offset is `widened_index * sizeof(T)`; the multiplication happens after the widening
- the result of `ptr - ptr` is always `isize`, regardless of the pointer's element type
- `p += n`, `p -= n`, `p++`, `p--` are defined as `p = p + n`, `p = p - n`, `p = p + 1`, `p = p - 1`, and follow the same rules

Rule E2 (comparison operators): for operations `==` `!=` `<` `>` `<=` `>=`
- operands are analyzed with no outer expected type; the sibling rule applies between them
- for `==` `!=`:
    * both operands must have the same type after applying implicit conversion rules
    * one operand may be a pointer and the other may be `nil`
    * `bool` operands are comparable only with `bool`

- for `<` `>` `<=` `>=`:
    * both operands must have the same type after applying implicit conversion rules, or
    * both operands must be pointers of the same type
    * `bool` operands are not ordered

- the result has type `bool`, or is an untyped boolean if both operands are untyped

Rule E3 (logical operators): for operations `and` `or`
- both operands must have type `bool` (or be untyped booleans); no conversion is applied
- a non-`bool` operand is an error (`x != nil`, `n != 0`, etc. must be written explicitly)
- operands are self-determined
- the result has type `bool`, or is an untyped boolean if both operands are untyped

Rule E4 (unary operators): for operations `-` `~`
- for `-`:
    * the operand must be a numeric type, or an untyped numeric value
    * negating a typed unsigned value is an error
- for `~`:
    * the operand must be an integer type, or an untyped integer-like value
- the result has the same type or kind as the operand

Rule E5 (unary operator): for operations `!` `not`
- the operand must have type `bool` (or be an untyped boolean); no conversion is applied
- the operand is self-determined
- the result has type `bool`, or is an untyped boolean if the operand is untyped

Rule E6 (address-of operator): for operation `&`
- applies to any lvalue expression
- cannot take address of `nil`, of an rvalue, or of an untyped value
- result is a pointer to the operand's type
- `&arr` where `arr` is `T[N]` yields a pointer to the array type; to obtain an element pointer use `ptrcast` (Rule U3)

Rule E7 (dereference operator): for operation `*`
- the operand must be a pointer type
- the operand must not be `void*` or `const void*`
- result is the type pointed to by the operand, and is an lvalue

Rule E8 (subscript operator): for operation `expr[index]`
- `expr` must be a pointer type `T*` or an array type `T[N]`; no array-to-pointer conversion is involved (Rule C11)
- the index follows the same rules as Rule E1-PTR:
    * self-determined
    * any typed integer type is accepted; evaluated in its own type, then sign-extended to `isize` (signed) or zero-extended to `usize` (unsigned)
    * wider than the pointer width is an error
    * an untyped integer-like index is fitted to `isize`
- a constant negative index into an array `T[N]` is an error
- a constant index greater than or equal to `N` into an array `T[N]` is an error
- the result type is `T`, and an lvalue

### 11. Implicit Conversion Rules

These rules govern typed values. Untyped values are not converted: they are fitted or defaulted (Section 5).

Rule C1: a value of type `T` can be implicitly converted to type `T` (identity conversion)

Rule C2: integer widening with the same signedness is allowed, along these chains (and transitively):
- `int8` -> `int16` -> `int32` -> `isize` -> `int64`
- `uint8` -> `uint16` -> `uint32` -> `usize` -> `uint64`
- never `int64` -> `isize` or `uint64` -> `usize`: it truncates on 32-bit targets

Rule C3: conversions between signed and unsigned integers
- unsigned -> signed is allowed only if the signed type is wider than the unsigned type on every target:
    * `uint8` -> `int16`, `int32`, `isize`, `int64`
    * `uint16` -> `int32`, `isize`, `int64`
    * `uint32` -> `int64`
- never `uint32` -> `isize` (equal width on 32-bit targets), and never from `uint64` or `usize` to any signed type
- signed -> unsigned is never implicit

Rule C4: no implicit conversions from floating-point to integer types

Rule C5: integer to floating-point conversions are allowed only when the integer type is small enough that all values can be exactly represented in the float type:
- `int8`, `int16`, `uint8`, `uint16` -> `float32` or `float64`
- `int32`, `uint32` -> `float64` only

Rule C6: floating-point conversions
- `float32` -> `float64` is allowed (lossless)
- `float64` -> `float32` is never implicit

Rule C7: no implicit conversions between pointer types except:
- `T*` -> `void*` (widening to generic pointer)
- `T*` -> `const T*` (adding const qualifier)
- `nil` -> `T*`
- `nil` -> `const T*`
- `nil` -> `void*`
- `nil` -> `const void*`
- `void*` -> `T*` requires an explicit `ptrcast`

Rule C8: no implicit conversions between array types

Rule C9: no implicit conversion from `const T*` to `T*` for any type category
- implicit stripping of `const` qualifier is forbidden
- an explicit `ptrcast` is required to remove `const`

Rule C10: implicit conversion from `T*` to `const T*` is allowed for any type `T`

Rule C11: no implicit array-to-pointer conversion
- an array `T[N]` or `T[]` never converts implicitly to a pointer, in any context: assignment, initialization, return, or function argument
- converting an array to a pointer requires `ptrcast` (Rule U3)
- consequently `sizeof`, `lenof`, `&`, and `[]` need no special exemption: an array is always an array

Rule C12: no implicit conversions between `struct`/`union` types
- even if the internal layout is identical, struct/union types are distinct

Rule C13: no implicit conversion to or from `bool`
- `bool` does not convert implicitly to integer types, and integers or pointers do not convert implicitly to `bool`
- use `cast` (Rule S2) or an explicit comparison

Rule C14: unification of typed operands
- applies to the operands of binary operators other than shifts, and to the branches of a ternary
- if the operand types differ and exactly one converts implicitly to the other (Rules C2, C3, C5, C6), both are converted to that type
- if neither converts to the other (for example `int32` and `uint32`, `int8` and `uint8`, `int32` and `float32`), it is an error and an explicit cast is required
- pointers are governed by Rule C7 and are not unified

### 12. Cast Type Hierarchy

Viper provides four levels of type conversions:

#### Level 1: Implicit Conversions (automatic)

- no cast required
- governed by implicit conversion rules C1-C14 for typed values, and by fitting (UT4) for untyped values
- only fully safe, lossless conversions

#### Level 2: Explicit Conversions

Syntax: `cast(T, expr)` or `T(expr)`

Rule S1: `cast` performs well-defined conversions that are not safe enough to be implicit

Rule S2: `cast` is valid for:
- all implicit conversions described in Section 11
- `bool` to numeric types (false = 0, true = 1)
- numeric types to `bool` (0 = false, non-zero = true)
- converting between a `type X = T` definition and its underlying type `T`

Rule S3: `cast` preserves value semantics where possible, with predictable behavior for edge cases

Rule S4: `cast` is not valid for any conversion that reinterprets memory or changes pointer provenance
- `void*` to `T*`, removing `const`, and array to pointer require `ptrcast`; pointer to integer requires `bitcast`

Rule S5: casts of untyped values
- `cast(T, v)` first tries to fit `v` to `T` (Rule UT4): `uint8(200)` is valid, `uint8(300)` is an error
- if `v` cannot be fitted to `T` by kind (for example `bool(1)`), `v` takes its default type and the normal rules of `cast` apply
- `intcast`, `floatcast`, `bitcast` do not fit: `v` takes its default type first, then the cast applies. `intcast(uint8, 300)` yields 44, `intcast(uint8, -1)` yields 255, and `bitcast(float32, 0x3F800000)` yields 1.0
- `ptrcast` fits an untyped integer-like source to `usize`: `ptrcast(uint32*, 0x4000)` is valid
- the argument of a cast is never given an expected type by the cast

#### Level 3: Specialized Conversions

Syntax: `intcast(T, expr)`, `floatcast(T, expr)`, `bitcast(T, expr)`, `ptrcast(T, expr)`

Rule U0: destination kinds
- the destination `T` of `intcast` must be an integer or platform integer type
- the destination of `floatcast` must be a floating type
- the destination of `ptrcast` must be a pointer type, including function pointer types
- `bitcast` has no destination restriction; it requires identical sizes (Rule U4)
- a destination of the wrong kind is an error, even if the source would be valid

Rule U1: `intcast` — lossy conversions to integers
- source: any integer or platform integer type, or any floating type
- integer source: wrap-around semantics; covers narrowing and signed <-> unsigned
- floating source: truncation toward zero; the result is platform-defined if the value is out of range or NaN
- `bool` and pointer sources are not accepted (use `cast` and `bitcast`)

Rule U2: `floatcast` — lossy conversions to floating types
- source: any integer, platform integer, or floating type
- integer source: rounded to the nearest representable value
- `float64` -> `float32`: rounded to the nearest value; a magnitude out of range becomes infinity

Rule U3: `ptrcast` — pointer reinterpretation
- source: any pointer type, any function pointer type, an array, or `usize`/`isize`
- pointer -> pointer: includes `void*` <-> `T*`, and adding or removing `const` on the pointee
- function pointer -> function pointer
- array -> pointer: `T[N]` or `T[]` -> `T*` yields the address of the first element, `const T[N]` -> `const T*`; any other pointer target type reinterprets that address
- `usize`/`isize` -> pointer: the integer is the address; other integer types need `intcast` first
- pointer -> integer is not a `ptrcast`; use `bitcast` to `usize` or `isize`

Rule U4: `bitcast` — raw bit reinterpretation
- reinterprets the bit pattern of the source as the target type without any value conversion
- source and target types must have identical size in bytes
- the source must satisfy the alignment requirements of the target type
- commonly used for type punning (e.g. `float32` <-> `uint32`) and for pointer -> `usize`/`isize`

#### Level 4: Assignment and Context Rules

Rule A1: for variable declarations
- `var x : T = expr`:
    * `T` is the expected type of `expr` (Rule X1); it is a hint, not a conversion
    * untyped values reached through transparent nodes are fitted to `T` (Rule UT4)
    * the resulting type of `expr` must then be implicitly convertible to `T`
    * explicit casts are required for non-implicit conversions
    * when `T` is a pointer type and `expr` is a pointer arithmetic expression, see Rule E1-C
- `var x = expr`:
    * `expr` is self-determined; an untyped result takes its default type (Rule UT5), and `x` has the resulting type
    * `var x = nil` is an error; `var x = 'a'` gives `uint8`; `var x = sizeof(T)` gives `usize`

Rule A2: for assignment `x = expr` where `x` has type `T`
- `x` must be a non-`const` lvalue
- `T` is the expected type of `expr` (Rule X1)
- if `expr`'s type is not `T`, an implicit conversion must be valid by rules C1-C14
- otherwise, an explicit cast of the appropriate level is required

Rule A3: for compound assignment `x op= expr`
- defined as `x = x op expr`, with `x` evaluated once
- all rules of `op` apply, including pointer arithmetic (Rule E1-PTR) and shifts
- `x++` and `x--` are defined as `x += 1` and `x -= 1`

## Open Questions

- enum types: should untyped integers fit them, or only enum members and `cast`?
- char literals above 0x7F: code point or error? What is the value of `'€'`?
- implementation limit of untyped integer and floating precision (at least 128 bits and `float64`?)
- `def` with non-numeric constant expressions: strings, addresses of globals, arrays
- runtime division by zero, and signed overflow: wrap (like unsigned) or undefined?
- `intcast` of an out-of-range floating value or NaN: platform-defined, saturating, or an error?
- variadic arguments narrower than `int32` or `float32`: promoted as in C?
- `T[]` flexible array in structs: can it be indexed directly, and is `lenof` defined for it?
- `ptr - ptr` with different `const` qualification: allowed (current rule), but should it also require both to point into the same object?