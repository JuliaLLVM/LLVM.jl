# The bulk of LLVM's object model consists of values, which comprise a very rich type
# hierarchy.

@vocabulary IR Value

"""
    LLVM.Value

Abstract type representing an LLVM value.

# Properties

    bb.name
    bb.name = name::AbstractString

The name of the basic block, like that of other values.

    val.value_type

The type of the value.

    val.name
    val.name = name::AbstractString

The name of the value, or an empty string if it is unnamed. When assigning a name that is
already in use in the same function or module, LLVM makes it unique by adding a suffix.

    val.context

The context in which the value was created.

    val.uses

The uses of the value, as a read-only view that can be iterated. Each [`LLVM.Use`](@ref)
refers to the `user` that has the value as an operand. Since LLVM 21, constants like
integers do not keep track of their uses, so their `uses` are always empty.
Changing operands or erasing users while iterating may invalidate the next use.

    val.users

The users of the value, i.e., the `user` of each of its `uses`, as a read-only view that
can be iterated. Like C++'s `Value::users()`, a user that uses the value multiple times
(e.g., `add %x, %x`) occurs multiple times.
For destructive traversal, collect distinct users first, e.g., `unique(collect(val.users))`.
Such a snapshot does not protect users erased indirectly by another transformation.
"""
abstract type Value end
@properties Value

# subtypes must be immutable structs with a single `ref::API.LLVMValueRef` field
# (see `check_layout`)
@inline function Base.unsafe_convert(::Type{API.LLVMValueRef},
                                      @nospecialize(val::Value))
    typecheck_enabled && check_layout(typeof(val), API.LLVMValueRef)
    unsafe_load_ref(API.LLVMValueRef, val)
end

@inline propref(@nospecialize(x::Value)) = Base.unsafe_convert(API.LLVMValueRef, x)
field_prop(@nospecialize(x::Value), ::Val{S}) where {S} = property_error(x, S)

# avoid specializing the conversions performed by `ccall` on the concrete wrapper type.
# wrappers consist of nothing but their reference, so there's nothing else to keep alive.
Base.cconvert(::Type{API.LLVMValueRef}, @nospecialize(obj::Value)) = obj
function Base.cconvert(::Type{Ptr{API.LLVMValueRef}},
                       @nospecialize(objs::Vector{<:Value}))
    R = API.LLVMValueRef
    R[Base.unsafe_convert(R, obj) for obj in objs]
end

@inline function value_refs(@nospecialize(objs::AbstractVector))
    objs isa Vector{Value} && return collect_vector_refs(API.LLVMValueRef, objs)
    return Base.inferencebarrier(_value_refs)(objs)::Vector{API.LLVMValueRef}
end
_value_refs(objs::AbstractVector) = collect_refs(API.LLVMValueRef, objs)

const value_kinds = Vector{Type}(fill(Nothing, typemax(API.LLVMValueKind)+1))
function identify(::Type{Value}, ref::API.LLVMValueRef)
    kind = API.LLVMGetValueKind(ref)
    typ = @inbounds value_kinds[kind+1]
    typ === Nothing && error(lazy"Unknown value kind $kind")
    return typ
end
Base.@nospecializeinfer function register(@nospecialize(T::Type{<:Value}),
                                          kind::API.LLVMValueKind)
    # instructions are identified further by their opcode
    T === Instruction || check_layout(T, API.LLVMValueRef)
    value_kinds[kind+1] = T
end

function refcheck(::Type{T}, ref::API.LLVMValueRef) where T<:Value
    ref==C_NULL && throw(UndefRefError())
    if typecheck_enabled
        T′ = identify(Value, ref)
        if T != T′
            error("invalid conversion of $T′ value reference to $T")
        end
    end
end

# Construct a concretely typed value object from an abstract value ref
function Value(ref::API.LLVMValueRef)
    ref == C_NULL && throw(UndefRefError())
    T = identify(Value, ref)
    # values that the C API doesn't know are reported as instructions (see
    # `identify(::Type{Instruction}, ...)`)
    T === Instruction && return unsafe_wrap_ref(identify(Instruction, ref), ref)::Value
    return unsafe_wrap_ref(T, ref)::Value
end


## general APIs

@vocabulary IR isconstant, isundef, ispoison, context

@inline value_type(@nospecialize(val::Value)) = LLVMType(API.LLVMTypeOf(val))

# defer size queries to the LLVM type (where we'll error)
Base.sizeof(val::Value) = sizeof(value_type(val))

@inline name(@nospecialize(val::Value)) = unsafe_string(API.LLVMGetValueName(val))

name!(val::Value, name::AbstractString) = API.LLVMSetValueName(val, name)

@property Value value_type
@property Value name name!

@vocabulary IR take_name!, strip_pointer_casts, strip_pointer_casts_and_aliases,
               strip_inbounds_offsets, is_used_by_metadata

"""
    take_name!(val::Value, from::Value)

Give `val` the name of `from`, which becomes unnamed. Unlike assigning the name, this avoids
LLVM making the name unique (by adding a suffix) because `from` still uses it.
"""
take_name!(val::Value, from::Value) = (API.LLVMExtraTakeName(val, from); val)

"""
    strip_pointer_casts(val::Value)

Strip pointer casts from a value, like C++'s `Value::stripPointerCasts`: bitcasts, address
space casts, and `getelementptr` instructions or constant expressions with all-zero
indices. Returns the underlying value, or `val` itself if it isn't a cast. This does not
look through global aliases; see [`strip_pointer_casts_and_aliases`](@ref) for that.
"""
strip_pointer_casts(val::Value) = Value(API.LLVMExtraStripPointerCasts(val))

"""
    strip_pointer_casts_and_aliases(val::Value)

Strip pointer casts from a value, like [`strip_pointer_casts`](@ref), and also look through
global aliases to the value they alias.
"""
strip_pointer_casts_and_aliases(val::Value) =
    Value(API.LLVMExtraStripPointerCastsAndAliases(val))

"""
    strip_inbounds_offsets(val::Value)

Strip pointer casts and `inbounds` offsets from a value. Like C++'s
`Value::stripInBoundsOffsets`, this works like [`strip_pointer_casts`](@ref), but also
looks through `getelementptr inbounds` with any indices, and through calls that return one
of their arguments (with the `returned` attribute).
"""
strip_inbounds_offsets(val::Value) = Value(API.LLVMExtraStripInBoundsOffsets(val))

"""
    is_used_by_metadata(val::Value)

Check whether metadata refers to a value, e.g., debug information (a debug record, or the
arguments of a debug intrinsic), like C++'s `Value::isUsedByMetadata`. This does not
consider metadata attached to the value itself, and may be true when the metadata that
referred to the value no longer exists.
"""
is_used_by_metadata(val::Value) = API.LLVMExtraIsUsedByMetadata(val) |> Bool

Base.string(val::Value) = unsafe_message(API.LLVMPrintValueToString(val))

# by default, only print the value type and its name or address
function Base.show(io::IO, val::Value)
    if !isempty(name(val))
        print(io, nameof(typeof(val)), "(\"", name(val), "\")")
    else
        print(io, nameof(typeof(val)))
        @printf(io, "(%p)", val.ref)
    end
end

# when more output is requested, render the value (which may print multiple lines)
function Base.show(io::IO, ::MIME"text/plain", val::Value)
    print(io, strip(string(val)))
end

"""
    isconstant(val::LLVM.Value)

Check if the given value is a constant value.
"""
isconstant(val::Value) = API.LLVMIsConstant(val) |> Bool

"""
    isundef(val::LLVM.Value)

Check if the given value is an undef value.
"""
isundef(val::Value) = API.LLVMIsUndef(val) |> Bool

"""
    ispoison(val::LLVM.Value)

Check if the given value is a poison value.
"""
ispoison(val::Value) = API.LLVMIsPoison(val) |> Bool

context(val::Value) = Context(API.LLVMGetValueContext(val))

@property Value context


## user values

include("value/user.jl")


## constants

include("value/constant.jl")


## usage

@vocabulary IR replace_uses!, replace_metadata_uses!, Use

"""
    replace_uses!(old::LLVM.Value, new::LLVM.Value)

Replace all uses of an `old` value with `new`, like C++'s `Value::replaceAllUsesWith`.

This includes the uses in metadata, e.g., the locations of debug intrinsics, except that
metadata uses that would become invalid are dropped: those of a constant replaced by a
non-constant value, and those of a local value replaced by one in a function with another
`DISubprogram`. To only replace the uses in metadata, use [`replace_metadata_uses!`](@ref).

    replace_uses!(user::LLVM.User, from::LLVM.Value, to::LLVM.Value) -> Bool

Replace the uses of `from` in the operands of `user` with `to`, like C++'s
`User::replaceUsesOfWith`, returning whether there were any. For a debug intrinsic, this
also replaces `from` in its location operands, which are wrapped in metadata. As with
assigning to `user.operands`, the operands of constants other than global values cannot be
changed, and `to` must be valid in the place of `from`, e.g., have the same type.
"""
replace_uses!(old::Value, new::Value) = API.LLVMReplaceAllUsesWith(old, new)

function replace_uses!(user::User, from::Value, to::Value)
    user isa Constant && !(user isa GlobalValue) &&
        throw(ArgumentError(lazy"Cannot change the operands of a $(typeof(user))"))
    user isa GlobalValue && !(to isa Constant) &&
        throw(ArgumentError("The operands of a global value must be constants"))
    API.LLVMExtraReplaceUsesOfWith(user, from, to) |> Bool
end

"""
    replace_metadata_uses!(old::LLVM.Value, new::LLVM.Value)

Replace all uses of an `old` value in metadata with `new`. Before LLVM 18, the values need
to have the same type, unless both are global values (e.g., when replacing a function by
one with another signature, using typed pointers).
"""
function replace_metadata_uses!(old::Value, new::Value)
    if atleast(18) || value_type(old) == value_type(new)
        API.LLVMReplaceAllMetadataUsesWith(old, new)
        return
    end

    # before LLVM 18, metadata uses can only be replaced by a value of the same type. this
    # happens with typed pointers, e.g., when replacing a function by one with another
    # signature, so we replace by a bitcast to the old type, and then look for the bitcast
    # in the module's metadata to replace it by the new value itself.
    (old isa GlobalValue && new isa GlobalValue && value_type(old) isa PointerType &&
     value_type(new) isa PointerType) ||
        throw(ArgumentError("Before LLVM 18, metadata uses of a value can only be replaced by a value of another type if both are global values"))
    compat_new = const_bitcast(new, value_type(old))
    API.LLVMReplaceAllMetadataUsesWith(old, compat_new)

    # peek into module-level metadata, like the list of kernels, to get rid of the bitcast
    # (see https://discourse.llvm.org/t/replacing-module-metadata-uses-of-function/62431/4)
    visited = Set()
    worklist = Metadata[]
    for (_, nmd) in metadata(parent(new))
        append!(worklist, operands(nmd))
    end
    while !isempty(worklist)
        md = pop!(worklist)
        md in visited && continue
        push!(visited, md)
        for (i, op) in enumerate(operands(md))
            if op isa ValueAsMetadata && Value(op) == compat_new
                operands(md)[i] = Metadata(new)
            elseif op isa MDTuple
                push!(worklist, op)
            end
        end
    end
    return
end

"""
    LLVM.Use

A use of a value in the IR, with properties for both the `user` and the used `value`.

# Properties

    use.user

The user of the use, i.e., the value that has the used value as an operand.

    use.value

The used value of the use.

    use.operand_index

The (1-based) index of the use in the operands of its user, i.e., `use.user.operands[i]`
is `use.value`.

    use.argument_index

If the user is a call, the (1-based) index of the call argument that is the use, or
`nothing` if the use is not an argument (e.g., because it is the called function, or an
operand of an operand bundle). See also [`iscallee`](@ref).

    use.bundle_index

If the user is a call, the (1-based) index in the `operand_bundles` of the call of the
operand bundle that the use is an input of, or `nothing` if the use is not the input of a
bundle, like C++'s `CallBase::isBundleOperand` and `getOperandBundleForOperand`.
"""
@checked struct Use
    ref::API.LLVMUseRef
end
@properties Use

Base.unsafe_convert(::Type{API.LLVMUseRef}, use::Use) = use.ref

user(use::Use) =  Value(API.LLVMGetUser(     use))

value(use::Use) = Value(API.LLVMGetUsedValue(use))

operand_index(use::Use) = Int(API.LLVMExtraGetOperandNo(use)) + 1

function argument_index(use::Use)
    call = user(use)
    call isa CallBase || return nothing
    i = operand_index(use)
    return i <= API.LLVMGetNumArgOperands(call) ? i : nothing
end

@property Use user
@property Use value
@property Use operand_index
@property Use argument_index

function bundle_index(use::Use)
    i = API.LLVMExtraGetUseBundleIndex(use)
    return i < 0 ? nothing : Int(i) + 1
end

@property Use bundle_index

@vocabulary IR iscallee

"""
    iscallee(use::Use)

Check whether the use is the called operand of a call, `invoke` or `callbr` instruction.
The same value can also be used as an argument of the call, which is a different use.
"""
function iscallee(use::Use)
    call = user(use)
    # the called operand is the last operand of a call
    return call isa CallBase && operand_index(use) == API.LLVMGetNumOperands(call)
end

# use iteration

struct ValueUseSet
    val::Value
end

uses(val::Value) = ValueUseSet(val)

@property Value uses

Base.eltype(::Type{ValueUseSet}) = Use

@inline function Base.iterate(iter::ValueUseSet, state=first_use(iter.val))
    state == C_NULL ? nothing : (Use(state), API.LLVMGetNextUse(state))
end

first_use(val::Value) = API.LLVMGetFirstUse(val)
# LLVM 21 removed the uselist from ConstantData values
first_use(val::ConstantData) = atleast(21) ? C_NULL : API.LLVMGetFirstUse(val)

Base.IteratorSize(::Type{ValueUseSet}) = Base.SizeUnknown()

struct ValueUserSet
    val::Value
end

users(val::Value) = ValueUserSet(val)

@property Value users

Base.eltype(::Type{ValueUserSet}) = User

@inline function Base.iterate(iter::ValueUserSet, state=first_use(iter.val))
    state == C_NULL ? nothing : (Value(API.LLVMGetUser(state))::User,
                                 API.LLVMGetNextUse(state))
end

Base.IteratorSize(::Type{ValueUserSet}) = Base.SizeUnknown()
