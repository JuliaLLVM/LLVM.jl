# An instruction builder represents a point within a basic block and is the exclusive means
# of building instructions using the C interface.

# instruction builders are thin wrappers around the C API, so don't specialize them on the
# concrete type of their operands (which would compile them for every combination).
#
# arguments declared as `Integer` then reach the C API wrappers abstractly typed. Julia
# only obeys `@inline` for concrete argument types; otherwise its cost model decides, and the
# dynamic conversion of such arguments can make a wrapper too costly to inline. so integers
# are converted to the C type here.
@nospecialize

@vocabulary Build IRBuilder, InsertionPoint,
                  position!

"""
    IRBuilder

An instruction builder, which is used to build instructions within a basic block.

# Properties

    builder.context

The context of the instruction builder.

    builder.insert_block

The basic block that the instruction builder inserts instructions into, or `nothing` if the
builder is not positioned.

    builder.position

The [`InsertionPoint`](@ref) where the instruction builder inserts instructions, or
`nothing` if the builder is not positioned. See [`position!`](@ref) to change it.

    builder.debug_location
    builder.debug_location = loc::Union{Metadata,MetadataAsValue,Nothing}

The debug location that the instruction builder attaches to the instructions it creates,
or `nothing` if no location is set. Assigning `nothing` clears the location.

To give an existing instruction the builder's location, assign it to the instruction
instead: `inst.debug_location = builder.debug_location`.
"""
@checked struct IRBuilder
    ref::API.LLVMBuilderRef
    library::Library
end
@properties IRBuilder

# wrap a handle of the current library
IRBuilder(ref::API.LLVMBuilderRef) = IRBuilder(ref, library())

argument_library(builder::IRBuilder) = builder.library

Base.unsafe_convert(::Type{API.LLVMBuilderRef}, builder::IRBuilder) =
    mark_use(builder).ref

"""
    IRBuilder()

Create a new, unpositioned instruction builder.

This object needs to be disposed of using [`dispose`](@ref).
"""
function IRBuilder()
    ctx = context()
    mark_alloc(IRBuilder(API.LLVMCreateBuilderInContext(ctx), ctx.library))
end

"""
    dispose(builder::IRBuilder)

Dispose of an instruction builder.
"""
dispose(builder::IRBuilder) = mark_dispose(API.LLVMDisposeBuilder, builder)

context(builder::IRBuilder) = Context(API.LLVMGetBuilderContext(builder), builder.library)

@property IRBuilder context

IRBuilder(@specialize(f::Core.Function), args...; kwargs...) =
    with_disposal(f, IRBuilder(args...; kwargs...))

Base.show(io::IO, builder::IRBuilder) = @printf(io, "IRBuilder(%p)", builder.ref)

function insert_block(builder::IRBuilder)
    ref = API.LLVMGetInsertBlock(builder)
    ref == C_NULL ? nothing : BasicBlock(ref)
end

@property IRBuilder insert_block

function insertion_point(builder::IRBuilder)
    anchor = Ref{API.LLVMValueRef}()
    head = Ref{API.LLVMBool}()
    bb = API.LLVMExtraGetInsertPoint(builder, anchor, head)
    bb == C_NULL && return nothing
    InsertionPoint{Instruction}(API.LLVMBasicBlockAsValue(bb), anchor[], Bool(head[]))
end

@property IRBuilder position => insertion_point

"""
    position!(builder::IRBuilder, pos::InsertionPoint{Instruction})

Position the instruction builder at the given insertion point, e.g.,
`position!(builder, LLVM.after(inst))` or `position!(builder, LLVM.at_end(bb))`. See
[`LLVM.before`](@ref), [`LLVM.after`](@ref), [`LLVM.at_begin`](@ref),
[`LLVM.at_end`](@ref) and [`LLVM.after_phis`](@ref) for the available positions.

Like C++'s `IRBuilder::SetInsertPoint`, positioning the builder before an instruction (which
includes `LLVM.after` an instruction that is not the last one) sets the debug location of
the builder to the one of that instruction, or on LLVM 18 and later, if that instruction is
a debug intrinsic, to the one of the next instruction that isn't (like C++'s
`Instruction::getStableDebugLoc`). Positioning the builder at the end of a block keeps its
debug location.
"""
function position!(builder::IRBuilder, pos::InsertionPoint{Instruction})
    bb = check_valid(pos)
    API.LLVMGetBuilderContext(builder) == API.LLVMGetValueContext(bb) ||
        throw(ArgumentError("Cannot position an instruction builder in another context"))
    API.LLVMExtraPositionBuilder(builder, bb, pos.anchor, pos.head)
    return
end

"""
    position!(f, builder::IRBuilder, pos::InsertionPoint{Instruction})

Temporarily position the instruction builder at the given insertion point while calling
`f()`, e.g.:

```julia
position!(builder, LLVM.after_phis(bb)) do
    # ...
end
```

Afterwards, the position and debug location of the builder are restored, also when `f`
throws or when the builder wasn't positioned before. Returns the value returned by `f`.
"""
function position!(@specialize(f::Core.Function), builder::IRBuilder,
                   pos::InsertionPoint{Instruction})
    old_pos = insertion_point(builder)
    old_loc = debug_location(builder)
    position!(builder, pos)
    try
        f()
    finally
        if old_pos === nothing
            position!(builder)
        else
            position!(builder, old_pos)
        end
        old_loc === nothing ? debug_location!(builder) : debug_location!(builder, old_loc)
    end
end

"""
    position!(builder::IRBuilder)

Clear the current position of the instruction builder.
"""
position!(builder::IRBuilder) = API.LLVMClearInsertionPosition(builder)

# LLVM.jl 9 positioned builders with `position!(builder, inst)` and `position!(builder, bb)`,
# which didn't make clear where instructions would be inserted
function position_hint(io, exc, argtypes, kwargs)
    exc.f === position! && length(argtypes) == 2 && argtypes[1] <: IRBuilder || return
    if argtypes[2] <: Instruction
        print(io, "\nTo position the builder next to an instruction, use ",
              "`position!(builder, LLVM.before(inst))` or `LLVM.after(inst)`.")
    elseif argtypes[2] <: BasicBlock
        print(io, "\nTo position the builder in a basic block, use ",
              "`position!(builder, LLVM.at_end(bb))`, `LLVM.at_begin(bb)` or ",
              "`LLVM.after_phis(bb)`.")
    end
end

function debug_location(builder::IRBuilder)
    ref = API.LLVMGetCurrentDebugLocation2(builder)
    ref == C_NULL ? nothing : Metadata(ref)
end

debug_location!(builder::IRBuilder) =
    API.LLVMSetCurrentDebugLocation2(builder, C_NULL)
debug_location!(builder::IRBuilder, loc::Metadata) =
    API.LLVMSetCurrentDebugLocation2(builder, loc)
debug_location!(builder::IRBuilder, loc::MetadataAsValue) =
    API.LLVMSetCurrentDebugLocation2(builder, Metadata(loc))

@property IRBuilder debug_location (builder, loc::Union{Metadata,MetadataAsValue,Nothing}) ->
    loc === nothing ? debug_location!(builder) : debug_location!(builder, loc)


## build methods

# TODO/IDEAS:
# - dynamic dispatch based on `value_type` (eg. disambiguating `add!` and `fadd!`)

# NOTE: the return values for these operations are, according to the C API, always a Value.
#       however, the C++ API learns us that we can be more strict.

@vocabulary Build ret!, br!, switch!, indirectbr!, invoke!, resume!, unreachable!,

                  binop!, add!, nswadd!, nuwadd!, fadd!, sub!, nswsub!, nuwsub!, fsub!,
                  mul!, nswmul!, nuwmul!, fmul!, udiv!, exactudiv!, sdiv!, exactsdiv!, fdiv!,
                  urem!, srem!, frem!, neg!, nswneg!, fneg!,

                  shl!, lshr!, ashr!, and!, or!, xor!, not!,

                  extract_element!, insert_element!, shuffle_vector!,

                  extract_value!, insert_value!,

                  alloca!, array_alloca!, malloc!, array_malloc!, memset!, memcpy!,
                  memmove!, free!, lifetime_start!, lifetime_end!, alignment_assumption!,
                  load!, store!, fence!,
                  atomic_rmw!, atomic_cmpxchg!,
                  gep!, inbounds_gep!, struct_gep!,

                  trunc!, zext!, sext!, fptoui!, fptosi!, uitofp!, sitofp!, fptrunc!,
                  fpext!, ptrtoint!, inttoptr!, bitcast!, addrspacecast!, zextorbitcast!,
                  sextorbitcast!, truncorbitcast!, cast!, pointercast!, intcast!, fpcast!,

                  icmp!, fcmp!, phi!, select!, call!, va_arg!, landingpad!,

                  globalstring!, globalstring_ptr!, isnull!, isnotnull!, ptrdiff!,

                  freeze!, assume!


# terminator instructions

ret!(builder::IRBuilder) =
    Instruction(API.LLVMBuildRetVoid(builder))

ret!(builder::IRBuilder, V::Value) =
    Instruction(API.LLVMBuildRet(builder, V))

function ret!(builder::IRBuilder, RetVals::AbstractVector{<:Value})
    vals = value_refs(RetVals)
    Instruction(API.LLVMBuildAggregateRet(builder, vals, length(vals)))
end

br!(builder::IRBuilder, Dest::BasicBlock) =
    Instruction(API.LLVMBuildBr(builder, Dest))

br!(builder::IRBuilder, If::Value, Then::BasicBlock, Else::BasicBlock) =
    Instruction(API.LLVMBuildCondBr(builder, If, Then, Else))

switch!(builder::IRBuilder, V::Value, Else::BasicBlock, NumCases::Integer=10) =
    Instruction(API.LLVMBuildSwitch(builder, V, Else, NumCases))

indirectbr!(builder::IRBuilder, Addr::Value, NumDests::Integer=10) =
    Instruction(API.LLVMBuildIndirectBr(builder, Addr, NumDests))

function invoke!(builder::IRBuilder, Ty::LLVMType, Fn::Value, Args::AbstractVector{<:Value},
                 Then::BasicBlock, Catch::BasicBlock, Name::AbstractString="")
    name = api_string(Name)
    args = value_refs(Args)
    Instruction(API.LLVMBuildInvoke2(builder, Ty, Fn, args, length(args), Then, Catch,
                                     name))
end

resume!(builder::IRBuilder, Exn::Value) =
    Instruction(API.LLVMBuildResume(builder, Exn))

unreachable!(builder::IRBuilder) =
    Instruction(API.LLVMBuildUnreachable(builder))


# binary operations

binop!(builder::IRBuilder, Op::API.LLVMOpcode, LHS::Value, RHS::Value,
       Name::AbstractString="") =
    Value(API.LLVMBuildBinOp(builder, Op, LHS, RHS, Name))

add!(builder::IRBuilder, LHS::Value, RHS::Value, Name::AbstractString="") =
    Value(API.LLVMBuildAdd(builder, LHS, RHS, Name))

nswadd!(builder::IRBuilder, LHS::Value, RHS::Value, Name::AbstractString="") =
    Value(API.LLVMBuildNSWAdd(builder, LHS, RHS, Name))

nuwadd!(builder::IRBuilder, LHS::Value, RHS::Value, Name::AbstractString="") =
    Value(API.LLVMBuildNUWAdd(builder, LHS, RHS, Name))

fadd!(builder::IRBuilder, LHS::Value, RHS::Value, Name::AbstractString="") =
    Value(API.LLVMBuildFAdd(builder, LHS, RHS, Name))

sub!(builder::IRBuilder, LHS::Value, RHS::Value, Name::AbstractString="") =
    Value(API.LLVMBuildSub(builder, LHS, RHS, Name))

nswsub!(builder::IRBuilder, LHS::Value, RHS::Value, Name::AbstractString="") =
    Value(API.LLVMBuildNSWSub(builder, LHS, RHS, Name))

nuwsub!(builder::IRBuilder, LHS::Value, RHS::Value, Name::AbstractString="") =
    Value(API.LLVMBuildNUWSub(builder, LHS, RHS, Name))

fsub!(builder::IRBuilder, LHS::Value, RHS::Value, Name::AbstractString="") =
    Value(API.LLVMBuildFSub(builder, LHS, RHS, Name))

mul!(builder::IRBuilder, LHS::Value, RHS::Value, Name::AbstractString="") =
    Value(API.LLVMBuildMul(builder, LHS, RHS, Name))

nswmul!(builder::IRBuilder, LHS::Value, RHS::Value, Name::AbstractString="") =
    Value(API.LLVMBuildNSWMul(builder, LHS, RHS, Name))

nuwmul!(builder::IRBuilder, LHS::Value, RHS::Value, Name::AbstractString="") =
    Value(API.LLVMBuildNUWMul(builder, LHS, RHS, Name))

fmul!(builder::IRBuilder, LHS::Value, RHS::Value, Name::AbstractString="") =
    Value(API.LLVMBuildFMul(builder, LHS, RHS, Name))

udiv!(builder::IRBuilder, LHS::Value, RHS::Value, Name::AbstractString="") =
    Value(API.LLVMBuildUDiv(builder, LHS, RHS, Name))

sdiv!(builder::IRBuilder, LHS::Value, RHS::Value, Name::AbstractString="") =
    Value(API.LLVMBuildSDiv(builder, LHS, RHS, Name))

exactudiv!(builder::IRBuilder, LHS::Value, RHS::Value, Name::AbstractString="") =
    Value(API.LLVMBuildExactUDiv(builder, LHS, RHS, Name))

exactsdiv!(builder::IRBuilder, LHS::Value, RHS::Value, Name::AbstractString="") =
    Value(API.LLVMBuildExactSDiv(builder, LHS, RHS, Name))

fdiv!(builder::IRBuilder, LHS::Value, RHS::Value, Name::AbstractString="") =
    Value(API.LLVMBuildFDiv(builder, LHS, RHS, Name))

urem!(builder::IRBuilder, LHS::Value, RHS::Value, Name::AbstractString="") =
    Value(API.LLVMBuildURem(builder, LHS, RHS, Name))

srem!(builder::IRBuilder, LHS::Value, RHS::Value, Name::AbstractString="") =
    Value(API.LLVMBuildSRem(builder, LHS, RHS, Name))

frem!(builder::IRBuilder, LHS::Value, RHS::Value, Name::AbstractString="") =
    Value(API.LLVMBuildFRem(builder, LHS, RHS, Name))


# bitwise binary operations

shl!(builder::IRBuilder, LHS::Value, RHS::Value, Name::AbstractString="") =
    Value(API.LLVMBuildShl(builder, LHS, RHS, Name))

lshr!(builder::IRBuilder, LHS::Value, RHS::Value, Name::AbstractString="") =
    Value(API.LLVMBuildLShr(builder, LHS, RHS, Name))

ashr!(builder::IRBuilder, LHS::Value, RHS::Value, Name::AbstractString="") =
    Value(API.LLVMBuildAShr(builder, LHS, RHS, Name))

and!(builder::IRBuilder, LHS::Value, RHS::Value, Name::AbstractString="") =
    Value(API.LLVMBuildAnd(builder, LHS, RHS, Name))

or!(builder::IRBuilder, LHS::Value, RHS::Value, Name::AbstractString="") =
    Value(API.LLVMBuildOr(builder, LHS, RHS, Name))

xor!(builder::IRBuilder, LHS::Value, RHS::Value, Name::AbstractString="") =
    Value(API.LLVMBuildXor(builder, LHS, RHS, Name))


# vector operations

extract_element!(builder::IRBuilder, VecVal::Value, Index::Value, Name::AbstractString="") =
    Value(API.LLVMBuildExtractElement(builder, VecVal, Index, Name))

insert_element!(builder::IRBuilder, VecVal::Value, EltVal::Value, Index::Value,
                Name::AbstractString="") =
    Value(API.LLVMBuildInsertElement(builder, VecVal, EltVal, Index, Name))

shuffle_vector!(builder::IRBuilder, V1::Value, V2::Value, Mask::Value,
                Name::AbstractString="") =
    Value(API.LLVMBuildShuffleVector(builder, V1, V2, Mask, Name))


# aggregate operations

# check that an index selects an element of an aggregate type, as LLVM asserts this, and
# return the element type and the index as a `Cuint`. indices are often abstractly typed,
# so check other than `Int`s behind an inference barrier.
function aggregate_element(typ::LLVMType, idx::Integer)
    n = if typ isa StructType
        length(typ.elements)
    elseif typ isa ArrayType
        array_length(typ)
    else
        throw(ArgumentError("Cannot index into non-aggregate type $typ"))
    end
    i = idx isa Int ? checked_aggregate_index(idx, n, typ) :
        Base.inferencebarrier(checked_aggregate_index)(idx, n, typ)::Cuint
    elty = typ isa StructType ? typ.elements[Int(i)+1] : element_type(typ)
    return elty, i
end
function checked_aggregate_index(@specialize(idx), n::Int, typ::LLVMType)
    0 <= idx < n && idx <= typemax(Cuint) ||
        throw(ArgumentError("Index $idx is out of bounds for type $typ"))
    return Cuint(idx)
end

# the same for a path of indices (empty to select the aggregate itself)
aggregate_element(typ::LLVMType, indices::AbstractVector) =
    Base.inferencebarrier(aggregate_path)(typ, indices)::Tuple{LLVMType,Vector{Cuint}}
function aggregate_path(typ::LLVMType, @specialize(indices::AbstractVector))
    idxs = Vector{Cuint}(undef, length(indices))
    for (k, idx) in enumerate(indices)
        typ, idxs[k] = aggregate_element(typ, idx)
    end
    return typ, idxs
end

# check that a value can be inserted at an index or path, and return the converted indices
function check_inserted_value(agg::Value, val::Value, index_or_indices)
    elty, idx = aggregate_element(value_type(agg), index_or_indices)
    value_type(val) == elty ||
        throw(ArgumentError("Cannot insert a value of type $(value_type(val)) into an element of type $elty"))
    return idx
end

"""
    extract_value!(builder::IRBuilder, agg::Value, index::Integer, [name::AbstractString])
    extract_value!(builder::IRBuilder, agg::Value, indices::AbstractVector{<:Integer},
                   [name::AbstractString])

Extract an element from an aggregate value. The zero-based indices select the element,
like in textual IR: e.g., `extract_value!(builder, agg, [1, 0])` extracts the first element
of the second element of `agg`.

An empty vector of indices selects the value itself, which is returned without creating an
instruction (which requires at least one index) or changing its name, so that paths of any
length can be handled the same way. This also works for values that aren't aggregates.
"""
function extract_value!(builder::IRBuilder, AggVal::Value, Index::Integer,
                        Name::AbstractString="")
    _, idx = aggregate_element(value_type(AggVal), Index)
    Value(API.LLVMBuildExtractValue(builder, AggVal, idx, Name))
end

function extract_value!(builder::IRBuilder, AggVal::Value,
                        Indices::AbstractVector{<:Integer}, Name::AbstractString="")
    name = api_string(Name)
    _, idxs = aggregate_element(value_type(AggVal), Indices)
    isempty(idxs) && return AggVal
    Value(API.LLVMExtraBuildExtractValue(builder, AggVal, idxs, length(idxs), name))
end

"""
    insert_value!(builder::IRBuilder, agg::Value, val::Value, index::Integer,
                  [name::AbstractString])
    insert_value!(builder::IRBuilder, agg::Value, val::Value,
                  indices::AbstractVector{<:Integer}, [name::AbstractString])

Insert a value into an aggregate value, returning the updated aggregate. The zero-based
indices select the element to replace, like for [`extract_value!`](@ref). An empty vector
of indices replaces the whole aggregate (or other value): the inserted value, which must
have the same type, is returned without creating an instruction or changing its name.
"""
function insert_value!(builder::IRBuilder, AggVal::Value, EltVal::Value, Index::Integer,
                       Name::AbstractString="")
    idx = check_inserted_value(AggVal, EltVal, Index)
    Value(API.LLVMBuildInsertValue(builder, AggVal, EltVal, idx, Name))
end

function insert_value!(builder::IRBuilder, AggVal::Value, EltVal::Value,
                       Indices::AbstractVector{<:Integer}, Name::AbstractString="")
    name = api_string(Name)
    idxs = check_inserted_value(AggVal, EltVal, Indices)
    isempty(idxs) && return EltVal
    Value(API.LLVMExtraBuildInsertValue(builder, AggVal, EltVal, idxs, length(idxs), name))
end


# memory access and addressing operations

# address spaces are 24-bit numbers
function check_addrspace(addrspace)::Cuint
    addrspace isa Integer && 0 <= addrspace < 2^24 ||
        throw(ArgumentError("Address spaces must be integers between 0 and 2^24-1, got $addrspace"))
    return addrspace
end

"""
    alloca!(builder::IRBuilder, T::LLVMType, name::AbstractString=""; align=nothing,
            addrspace=nothing)

Allocate stack memory for a value of type `T`. By default, the allocation is aligned to the
preferred alignment of `T`; use `align` to specify a different alignment in bytes. The
memory is allocated in the alloca address space of the module's data layout, unless a
different `addrspace` is given.
"""
function alloca!(builder::IRBuilder, Ty::LLVMType, Name::AbstractString=""; align=nothing,
                 addrspace=nothing)
    align = check_alignment(align)
    inst = if addrspace === nothing
        Instruction(API.LLVMBuildAlloca(builder, Ty, Name))
    else
        Instruction(API.LLVMExtraBuildAlloca(builder, Ty, check_addrspace(addrspace),
                                             C_NULL, Name))
    end
    align === nothing || alignment!(inst, align)
    return inst
end

"""
    array_alloca!(builder::IRBuilder, T::LLVMType, count::Value, name::AbstractString="";
                  align=nothing, addrspace=nothing)

Allocate stack memory for `count` values of type `T`. See [`alloca!`](@ref) for the meaning
of `align` and `addrspace`.
"""
function array_alloca!(builder::IRBuilder, Ty::LLVMType, Val::Value,
                       Name::AbstractString="";
                       align=nothing, addrspace=nothing)
    align = check_alignment(align)
    inst = if addrspace === nothing
        Instruction(API.LLVMBuildArrayAlloca(builder, Ty, Val, Name))
    else
        Instruction(API.LLVMExtraBuildAlloca(builder, Ty, check_addrspace(addrspace), Val,
                                             Name))
    end
    align === nothing || alignment!(inst, align)
    return inst
end

malloc!(builder::IRBuilder, Ty::LLVMType, Name::AbstractString="") =
    Instruction(API.LLVMBuildMalloc(builder, Ty, Name))

array_malloc!(builder::IRBuilder, Ty::LLVMType, Val::Value, Name::AbstractString="") =
    Instruction(API.LLVMBuildArrayMalloc(builder, Ty, Val, Name))

# the alignments of the memory intrinsics are optional: `nothing` (or 0 when passed
# positionally) doesn't add an `align` attribute to the pointer argument
function memset!(builder::IRBuilder, Ptr::Value, Val::Value, Len::Value, Align::Integer)
    align = check_alignment(Align; allow_zero=true)::Cuint
    Instruction(API.LLVMBuildMemSet(builder, Ptr, Val, Len, align))
end
function memset!(builder::IRBuilder, Ptr::Value, Val::Value, Len::Value; align=nothing)
    align = check_alignment(align)
    memset!(builder, Ptr, Val, Len, something(align, 0))
end

function memcpy!(builder::IRBuilder, Dst::Value, DstAlign::Integer, Src::Value,
                 SrcAlign::Integer, Size::Value)
    dst_align = check_alignment(DstAlign; allow_zero=true)::Cuint
    src_align = check_alignment(SrcAlign; allow_zero=true)::Cuint
    Instruction(API.LLVMBuildMemCpy(builder, Dst, dst_align, Src, src_align, Size))
end
function memcpy!(builder::IRBuilder, Dst::Value, Src::Value, Size::Value;
                 dst_align=nothing, src_align=nothing)
    dst_align = check_alignment(dst_align)
    src_align = check_alignment(src_align)
    memcpy!(builder, Dst, something(dst_align, 0), Src, something(src_align, 0), Size)
end

function memmove!(builder::IRBuilder, Dst::Value, DstAlign::Integer, Src::Value,
                  SrcAlign::Integer, Size::Value)
    dst_align = check_alignment(DstAlign; allow_zero=true)::Cuint
    src_align = check_alignment(SrcAlign; allow_zero=true)::Cuint
    Instruction(API.LLVMBuildMemMove(builder, Dst, dst_align, Src, src_align, Size))
end
function memmove!(builder::IRBuilder, Dst::Value, Src::Value, Size::Value;
                  dst_align=nothing, src_align=nothing)
    dst_align = check_alignment(dst_align)
    src_align = check_alignment(src_align)
    memmove!(builder, Dst, something(dst_align, 0), Src, something(src_align, 0), Size)
end

free!(builder::IRBuilder, PointerVal::Value) =
    Instruction(API.LLVMBuildFree(builder, PointerVal))

# lifetime markers. LLVM 22 removed the size operand of `llvm.lifetime.start` and
# `llvm.lifetime.end` (llvm/llvm-project#150248), so the form of the call is taken from the
# signature of the intrinsic.

lifetime_start!(builder::IRBuilder, Ptr::Value) =
    lifetime_marker!(builder, "llvm.lifetime.start", Ptr)

lifetime_end!(builder::IRBuilder, Ptr::Value) =
    lifetime_marker!(builder, "llvm.lifetime.end", Ptr)

function lifetime_marker!(builder::IRBuilder, name::String, Ptr::Value)
    ptrtyp = value_type(Ptr)
    ptrtyp isa PointerType ||
        throw(ArgumentError("The operand of $name must be a pointer, got a value of type $ptrtyp"))
    bb = insert_block(builder)
    bb === nothing && throw(ArgumentError("The IRBuilder must be positioned to build $name"))
    mod = parent(parent(bb))

    fn = Function(mod, Intrinsic(name), LLVMType[ptrtyp])
    ft = function_type(fn)
    args = if length(parameters(ft)) == 2
        # before LLVM 22, pass the size that LLVM 22 implies from the alloca
        Value[ConstantInt(Int64(lifetime_size(mod, Ptr))), Ptr]
    else
        Value[Ptr]
    end
    return call!(builder, ft, fn, args)
end

function alignment_assumption!(builder::IRBuilder, ptr::Value, align::Integer)
    ptrtyp = value_type(ptr)
    ptrtyp isa PointerType ||
        throw(ArgumentError("Expected a pointer, got a value of type $ptrtyp"))
    bb = insert_block(builder)
    f = bb === nothing ? nothing : parent(bb)
    (f === nothing || API.LLVMGetGlobalParent(f) == C_NULL) &&
        throw(ArgumentError("The IRBuilder must be positioned in a function of a module to build an alignment assumption"))
    # LLVM silently truncates alignments that don't fit: before LLVM 23, it takes them as an
    # `unsigned`, and passes them as an integer of the size of a pointer
    bits = if version() >= v"23"
        64
    else
        min(32, bit_size(datalayout(parent(f)), ptrtyp))
    end
    (ispow2(align) && trailing_zeros(align) < bits) ||
        throw(ArgumentError(lazy"The alignment must be a power of 2 that fits in $bits bits, got $align"))
    Instruction(API.LLVMExtraBuildAlignmentAssumption(builder, ptr, align))
end

# the size in bytes of the object that `ptr` points to, or -1 if it is not known
function lifetime_size(mod::Module, ptr::Value)
    ptr isa AllocaInst || return -1
    typ = allocated_type(ptr)
    count = operands(ptr)[1]
    (count isa ConstantInt && width(value_type(count)) <= 64) || return -1
    (issized(typ) && !isscalable(typ)) || return -1
    # the number of elements is unsigned
    size, overflow = Base.mul_with_overflow(UInt64(abi_size(datalayout(mod), typ)),
                                            convert(UInt64, count))
    (overflow || size > typemax(Int64)) && return -1
    return Int64(size)
end

## memory accesses and atomics

# The keyword arguments of the builders below are validated before creating instructions,
# throwing an ArgumentError for IR that no supported version of LLVM accepts. Rules that
# depend on the LLVM version (e.g. vector operands) or the data layout are left to the
# verifier.

const NotAtomic = API.LLVMAtomicOrderingNotAtomic
const Unordered = API.LLVMAtomicOrderingUnordered
const Acquire = API.LLVMAtomicOrderingAcquire
const Release = API.LLVMAtomicOrderingRelease
const AcquireRelease = API.LLVMAtomicOrderingAcquireRelease

# the synchronization scope for an instruction created by `builder`, validated before
# creating the instruction. `nothing` is the default, system scope.
atomic_scope(builder::IRBuilder, ::Nothing) = SyncScope(1, context(builder))
atomic_scope(builder::IRBuilder, scope::SyncScope) =
    check_context(scope, context(builder))
atomic_scope(builder::IRBuilder, name::Union{AbstractString,Symbol}) =
    SyncScope(name isa Symbol ? String(name) : name; context=context(builder))

# atomic accesses must be of a byte-sized power-of-two size. only integers are checked, as
# the size of other types can depend on the data layout.
function check_atomic_type(@nospecialize(T::LLVMType), what::String)
    if T isa StructType || T isa ArrayType || T isa VoidType || T isa LabelType
        throw(ArgumentError("$what does not support values of type $(string(T))"))
    end
    if T isa IntegerType && !(width(T) >= 8 && ispow2(width(T)))
        throw(ArgumentError("$what requires a power-of-two number of bytes, got $(string(T))"))
    end
end

# `scope` is `nothing` or a validated synchronization scope
function set_access_flags!(inst::Instruction, ordering, scope, align, volatile)
    align === nothing || alignment!(inst, align)
    if ordering != NotAtomic
        ordering!(inst, ordering)
        scope === nothing || syncscope!(inst, scope)
    end
    volatile && volatile!(inst, true)
    return inst
end

"""
    load!(builder::IRBuilder, T::LLVMType, ptr::Value, name::AbstractString="";
          ordering=LLVM.AtomicOrdering.NotAtomic, scope=nothing, align=nothing,
          volatile=false)

Load a value of type `T` from `ptr`. The load is atomic if an `ordering` other than
`not_atomic` is given, in the synchronization `scope`: a [`SyncScope`](@ref) of the
builder's context, the name of one (e.g., `"agent"` or `:agent`), or `nothing` for the
default system scope, which is the same as `"system"` (e.g., `fence!(builder, ordering;
scope="system")` emits a plain `fence` without a `syncscope`). By default, the load is
aligned to the ABI alignment of `T`.
"""
function load!(builder::IRBuilder, Ty::LLVMType, PointerVal::Value, Name::AbstractString="";
               ordering::API.LLVMAtomicOrdering=NotAtomic, scope=nothing, align=nothing,
               volatile::Bool=false)
    scope = scope === nothing ? nothing : atomic_scope(builder, scope)
    if ordering != NotAtomic
        (ordering == Release || ordering == AcquireRelease) &&
            throw(ArgumentError("Atomic loads cannot have release semantics, got $(msgname(ordering))"))
        check_atomic_type(Ty, "An atomic load")
    elseif scope !== nothing && scope.id != 1
        throw(ArgumentError("Non-atomic loads cannot have a synchronization scope"))
    end
    align = check_alignment(align)
    inst = Instruction(API.LLVMBuildLoad2(builder, Ty, PointerVal, Name))
    set_access_flags!(inst, ordering, scope, align, volatile)
end

"""
    store!(builder::IRBuilder, val::Value, ptr::Value;
           ordering=LLVM.AtomicOrdering.NotAtomic, scope=nothing, align=nothing,
           volatile=false)

Store `val` to `ptr`. See [`load!`](@ref) for the meaning of the keyword arguments.
"""
function store!(builder::IRBuilder, Val::Value, Ptr::Value;
                ordering::API.LLVMAtomicOrdering=NotAtomic, scope=nothing, align=nothing,
                volatile::Bool=false)
    scope = scope === nothing ? nothing : atomic_scope(builder, scope)
    if ordering != NotAtomic
        (ordering == Acquire || ordering == AcquireRelease) &&
            throw(ArgumentError("Atomic stores cannot have acquire semantics, got $(msgname(ordering))"))
        check_atomic_type(value_type(Val), "An atomic store")
    elseif scope !== nothing && scope.id != 1
        throw(ArgumentError("Non-atomic stores cannot have a synchronization scope"))
    end
    align = check_alignment(align)
    inst = Instruction(API.LLVMBuildStore(builder, Val, Ptr))
    set_access_flags!(inst, ordering, scope, align, volatile)
end

"""
    fence!(builder::IRBuilder, ordering::LLVM.AtomicOrdering.T; scope=nothing)

Create a fence with the given ordering, which must be `acquire`, `release`, `acq_rel` or
`seq_cst`, in the given synchronization `scope` (see [`load!`](@ref)).
"""
function fence!(builder::IRBuilder, ordering::API.LLVMAtomicOrdering,
                singleThread::Bool=false, Name::AbstractString=""; scope=nothing)
    check_fence_ordering(ordering)
    if scope === nothing
        Instruction(API.LLVMBuildFence(builder, ordering, singleThread, Name))
    else
        singleThread && throw(ArgumentError("Cannot specify both singleThread and a scope"))
        fence!(builder, ordering, atomic_scope(builder, scope), Name)
    end
end

function fence!(builder::IRBuilder, ordering::API.LLVMAtomicOrdering, syncscope::SyncScope,
                Name::AbstractString="")
    check_fence_ordering(ordering)
    check_context(syncscope, context(builder))
    Instruction(API.LLVMBuildFenceSyncScope(builder, ordering, syncscope.id, Name))
end

check_available(op::API.LLVMAtomicRMWBinOp, lib::Library) =
    isavailable(op, lib.version.major) ||
        throw(ArgumentError("atomicrmw operation $(msgname(op)) is not supported by LLVM $(lib.version)"))

# check that an atomicrmw operation supports values of type T
function check_rmw_type(op::API.LLVMAtomicRMWBinOp, T::LLVMType)
    scalar_T = T isa VectorType ? element_type(T) : T
    if op == API.LLVMAtomicRMWBinOpXchg
        scalar_T isa Union{IntegerType,FloatingPointType,PointerType} ||
            throw(ArgumentError("atomicrmw xchg requires an integer, floating-point or pointer value, got $(string(T))"))
    elseif isfloatingpoint(op)
        scalar_T isa FloatingPointType ||
            throw(ArgumentError("atomicrmw $(msgname(op)) requires a floating-point value, got $(string(T))"))
    else
        scalar_T isa IntegerType ||
            throw(ArgumentError("atomicrmw $(msgname(op)) requires an integer value, got $(string(T))"))
    end
end

function _build_atomic_rmw!(builder::IRBuilder, op::API.LLVMAtomicRMWBinOp, Ptr::Value, Val::Value,
                            ordering::API.LLVMAtomicOrdering, syncscope::SyncScope)
    check_available(op, builder.library)
    check_context(syncscope, context(builder))
    if atleast(16, builder.library) && !atleast(19, builder.library)
        # operations that this C API doesn't define have to be passed as integers
        if Integer(op) > Integer(API.LLVMAtomicRMWBinOpFMin)
            return Instruction(API.LLVMExtraBuildAtomicRMWSyncScope(builder, Integer(op), Ptr,
                                                                   Val, ordering,
                                                                   syncscope.id))
        end
    end
    Instruction(API.LLVMBuildAtomicRMWSyncScope(builder, op, Ptr, Val, ordering,
                                                syncscope.id))
end

"""
    atomic_rmw!(builder::IRBuilder, op::LLVM.AtomicRMWBinOp.T, ptr::Value, val::Value,
                ordering::LLVM.AtomicOrdering.T; scope=nothing, align=nothing, volatile=false)

Atomically apply the operation `op` to the value at `ptr` and `val`, returning the old
value. The operation must be supported by the version of LLVM in use (see
[`LLVM.isavailable`](@ref)), and the ordering at least `monotonic`. See [`load!`](@ref)
for the meaning of the other keyword arguments; by default, the operation is aligned to the
size of the value.
"""
function atomic_rmw!(builder::IRBuilder, op::API.LLVMAtomicRMWBinOp, Ptr::Value, Val::Value,
                     ordering::API.LLVMAtomicOrdering; scope=nothing, align=nothing,
                     volatile::Bool=false)
    check_available(op, builder.library)
    is_stronger(ordering, Unordered) ||
        throw(ArgumentError("atomicrmw requires an ordering of at least monotonic, got $(msgname(ordering))"))
    T = value_type(Val)
    check_rmw_type(op, T)
    check_atomic_type(T, "atomicrmw")
    align = check_alignment(align)
    inst = _build_atomic_rmw!(builder, op, Ptr, Val, ordering, atomic_scope(builder, scope))
    align === nothing || alignment!(inst, align)
    volatile && volatile!(inst, true)
    return inst
end

atomic_rmw!(builder::IRBuilder, op::API.LLVMAtomicRMWBinOp, ptr::Value, val::Value,
            ordering::API.LLVMAtomicOrdering, singleThread::Bool) =
    atomic_rmw!(builder, op, ptr, val, ordering;
                scope=SyncScope(singleThread ? 0 : 1, context(builder)))

atomic_rmw!(builder::IRBuilder, op::API.LLVMAtomicRMWBinOp, ptr::Value, val::Value,
            ordering::API.LLVMAtomicOrdering, scope::SyncScope) =
    atomic_rmw!(builder, op, ptr, val, ordering; scope)

"""
    atomic_cmpxchg!(builder::IRBuilder, ptr::Value, cmp::Value, new::Value,
                    success::LLVM.AtomicOrdering.T,
                    failure::LLVM.AtomicOrdering.T=strongest_failure_ordering(success);
                    scope=nothing, align=nothing, volatile=false, weak=false)

Atomically compare the value at `ptr` with `cmp`, and if equal, replace it with `new`.
Returns a `{T, i1}` pair of the old value and whether it was replaced. The values must be
integers or pointers (compare floating-point values by bitcasting them to integers). Both
orderings must be at least `monotonic`, and the failure ordering cannot be `release` or
`acq_rel`. A `weak` cmpxchg may fail spuriously. See [`load!`](@ref) for the meaning of the
other keyword arguments; by default, the operation is aligned to the size of the value.
"""
function atomic_cmpxchg!(builder::IRBuilder, Ptr::Value, Cmp::Value, New::Value,
                         success::API.LLVMAtomicOrdering,
                         failure::API.LLVMAtomicOrdering=strongest_failure_ordering(success);
                         scope=nothing, align=nothing, volatile::Bool=false, weak::Bool=false)
    check_cmpxchg_orderings(success, failure)
    T = value_type(Cmp)
    T == value_type(New) ||
        throw(ArgumentError("cmpxchg requires values of the same type, got $(string(T)) and $(string(value_type(New)))"))
    T isa Union{IntegerType,PointerType} ||
        throw(ArgumentError("cmpxchg requires integer or pointer values, got $(string(T))"))
    check_atomic_type(T, "cmpxchg")
    align = check_alignment(align)
    inst = _build_atomic_cmpxchg!(builder, Ptr, Cmp, New, success, failure,
                                  atomic_scope(builder, scope))
    align === nothing || alignment!(inst, align)
    volatile && volatile!(inst, true)
    weak && weak!(inst, true)
    return inst
end

function _build_atomic_cmpxchg!(builder::IRBuilder, Ptr::Value, Cmp::Value, New::Value,
                         SuccessOrdering::API.LLVMAtomicOrdering,
                         FailureOrdering::API.LLVMAtomicOrdering, syncscope::SyncScope)
    check_context(syncscope, context(builder))
    Instruction(API.LLVMBuildAtomicCmpXchgSyncScope(builder, Ptr, Cmp, New, SuccessOrdering,
                                                    FailureOrdering, syncscope.id))
end

atomic_cmpxchg!(builder::IRBuilder, ptr::Value, cmp::Value, new::Value,
                success::API.LLVMAtomicOrdering, failure::API.LLVMAtomicOrdering,
                singleThread::Bool) =
    atomic_cmpxchg!(builder, ptr, cmp, new, success, failure;
                    scope=SyncScope(singleThread ? 0 : 1, context(builder)))

atomic_cmpxchg!(builder::IRBuilder, ptr::Value, cmp::Value, new::Value,
                success::API.LLVMAtomicOrdering, failure::API.LLVMAtomicOrdering,
                scope::SyncScope) =
    atomic_cmpxchg!(builder, ptr, cmp, new, success, failure; scope)

function gep!(builder::IRBuilder, Ty::LLVMType, Pointer::Value,
              Indices::AbstractVector{<:Value}, Name::AbstractString="")
    name = api_string(Name)
    indices = value_refs(Indices)
    Value(API.LLVMBuildGEP2(builder, Ty, Pointer, indices, length(indices), name))
end

function inbounds_gep!(builder::IRBuilder, Ty::LLVMType, Pointer::Value,
                       Indices::AbstractVector{<:Value}, Name::AbstractString="")
    name = api_string(Name)
    indices = value_refs(Indices)
    Value(API.LLVMBuildInBoundsGEP2(builder, Ty, Pointer, indices, length(indices), name))
end

function struct_gep!(builder::IRBuilder, Ty::StructType, Pointer::Value, Idx::Integer,
                     Name::AbstractString="")
    _, idx = aggregate_element(Ty, Idx)
    Value(API.LLVMBuildStructGEP2(builder, Ty, Pointer, idx, Name))
end

# conversion operations

trunc!(builder::IRBuilder, Val::Value, DestTy::LLVMType, Name::AbstractString="") =
    Value(API.LLVMBuildTrunc(builder, Val, DestTy, Name))

zext!(builder::IRBuilder, Val::Value, DestTy::LLVMType, Name::AbstractString="") =
    Value(API.LLVMBuildZExt(builder, Val, DestTy, Name))

sext!(builder::IRBuilder, Val::Value, DestTy::LLVMType, Name::AbstractString="") =
    Value(API.LLVMBuildSExt(builder, Val, DestTy, Name))

fptoui!(builder::IRBuilder, Val::Value, DestTy::LLVMType, Name::AbstractString="") =
    Value(API.LLVMBuildFPToUI(builder, Val, DestTy, Name))

fptosi!(builder::IRBuilder, Val::Value, DestTy::LLVMType, Name::AbstractString="") =
    Value(API.LLVMBuildFPToSI(builder, Val, DestTy, Name))

uitofp!(builder::IRBuilder, Val::Value, DestTy::LLVMType, Name::AbstractString="") =
    Value(API.LLVMBuildUIToFP(builder, Val, DestTy, Name))

sitofp!(builder::IRBuilder, Val::Value, DestTy::LLVMType, Name::AbstractString="") =
    Value(API.LLVMBuildSIToFP(builder, Val, DestTy, Name))

fptrunc!(builder::IRBuilder, Val::Value, DestTy::LLVMType, Name::AbstractString="") =
    Value(API.LLVMBuildFPTrunc(builder, Val, DestTy, Name))

fpext!(builder::IRBuilder, Val::Value, DestTy::LLVMType, Name::AbstractString="") =
    Value(API.LLVMBuildFPExt(builder, Val, DestTy, Name))

ptrtoint!(builder::IRBuilder, Val::Value, DestTy::LLVMType, Name::AbstractString="") =
    Value(API.LLVMBuildPtrToInt(builder, Val, DestTy, Name))

inttoptr!(builder::IRBuilder, Val::Value, DestTy::LLVMType, Name::AbstractString="") =
    Value(API.LLVMBuildIntToPtr(builder, Val, DestTy, Name))

bitcast!(builder::IRBuilder, Val::Value, DestTy::LLVMType, Name::AbstractString="") =
    Value(API.LLVMBuildBitCast(builder, Val, DestTy, Name))

addrspacecast!(builder::IRBuilder, Val::Value, DestTy::LLVMType, Name::AbstractString="") =
    Value(API.LLVMBuildAddrSpaceCast(builder, Val, DestTy, Name))

zextorbitcast!(builder::IRBuilder, Val::Value, DestTy::LLVMType, Name::AbstractString="") =
    Value(API.LLVMBuildZExtOrBitCast(builder, Val, DestTy, Name))

sextorbitcast!(builder::IRBuilder, Val::Value, DestTy::LLVMType, Name::AbstractString="") =
    Value(API.LLVMBuildSExtOrBitCast(builder, Val, DestTy, Name))

truncorbitcast!(builder::IRBuilder, Val::Value, DestTy::LLVMType, Name::AbstractString="") =
    Value(API.LLVMBuildTruncOrBitCast(builder, Val, DestTy, Name))

cast!(builder::IRBuilder, Op::API.LLVMOpcode, Val::Value, DestTy::LLVMType,
      Name::AbstractString="") =
    Value(API.LLVMBuildCast(builder, Op, Val, DestTy, Name))

# XXX: make this error with opaque pointers?
pointercast!(builder::IRBuilder, Val::Value, DestTy::LLVMType, Name::AbstractString="") =
    Value(API.LLVMBuildPointerCast(builder, Val, DestTy, Name))

intcast!(builder::IRBuilder, Val::Value, DestTy::LLVMType, Name::AbstractString="";
         signed::Bool=true) =
    Value(API.LLVMBuildIntCast2(builder, Val, DestTy, signed, Name))

fpcast!(builder::IRBuilder, Val::Value, DestTy::LLVMType, Name::AbstractString="") =
    Value(API.LLVMBuildFPCast(builder, Val, DestTy, Name))


# other operations

icmp!(builder::IRBuilder, Op::API.LLVMIntPredicate, LHS::Value, RHS::Value,
      Name::AbstractString="") =
    Value(API.LLVMBuildICmp(builder, Op, LHS, RHS, Name))

fcmp!(builder::IRBuilder, Op::API.LLVMRealPredicate, LHS::Value, RHS::Value,
      Name::AbstractString="") =
    Value(API.LLVMBuildFCmp(builder, Op, LHS, RHS, Name))

phi!(builder::IRBuilder, Ty::LLVMType, Name::AbstractString="") =
    Instruction(API.LLVMBuildPhi(builder, Ty, Name))

select!(builder::IRBuilder, If::Value, Then::Value, Else::Value, Name::AbstractString="") =
    Value(API.LLVMBuildSelect(builder, If, Then, Else, Name))

function call!(builder::IRBuilder, Ty::LLVMType, Fn::Value,
               Args::AbstractVector{<:Value}=Value[], Name::AbstractString="")
    name = api_string(Name)
    args = value_refs(Args)
    Instruction(API.LLVMBuildCall2(builder, Ty, Fn, args, length(args), name))
end

function call!(builder::IRBuilder, Ty::LLVMType, Fn::Value, Args::AbstractVector{<:Value},
               Bundles::AbstractVector{OperandBundle}, Name::AbstractString="")
    name = api_string(Name)
    args = value_refs(Args)
    # the bundles of a view are created when indexing it, so collect them to keep them alive
    bundles = Bundles isa Vector ? Bundles :
        Base.inferencebarrier(collect)(Bundles)::Vector{OperandBundle}
    GC.@preserve bundles begin
        brefs = bundle_refs(bundles)
        Instruction(API.LLVMBuildCallWithOperandBundles(builder, Ty, Fn, args, length(args),
                                                        brefs, length(brefs), name))
    end
end

va_arg!(builder::IRBuilder, List::Value, Ty::LLVMType, Name::AbstractString="") =
    Instruction(API.LLVMBuildVAArg(builder, List, Ty, Name))

landingpad!(builder::IRBuilder, Ty::LLVMType, PersFn::Value, NumClauses::Integer,
            Name::AbstractString="") =
    Instruction(API.LLVMBuildLandingPad(builder, Ty, PersFn, api_cuint(NumClauses), Name))

neg!(builder::IRBuilder, V::Value, Name::AbstractString="") =
    Value(API.LLVMBuildNeg(builder, V, Name))

nswneg!(builder::IRBuilder, V::Value, Name::AbstractString="") =
    Value(API.LLVMBuildNSWNeg(builder, V, Name))

fneg!(builder::IRBuilder, V::Value, Name::AbstractString="") =
    Value(API.LLVMBuildFNeg(builder, V, Name))

not!(builder::IRBuilder, V::Value, Name::AbstractString="") =
    Value(API.LLVMBuildNot(builder, V, Name))


# other build methods

#globalstring!(builder::IRBuilder, Str::String, Name::String="") =
#    Value(API.LLVMBuildGlobalString(builder, Str, Name))

# re-implementation for flexibility (exposing addrspace, add_null)
function globalstring!(mod::LLVM.Module, str::AbstractString, name::AbstractString="";
                       addrspace::Union{Integer,Nothing}=nothing, add_null::Bool=true)
    bytes = Vector{UInt8}(String(str))
    if add_null
        push!(bytes, 0x00)
    end
    constant = ConstantDataArray(bytes)

    gv = GlobalVariable(mod, value_type(constant), name,
                        something(addrspace, globals_addrspace(datalayout(mod))))
    alignment!(gv, 1)
    unnamed_addr!(gv, API.LLVMGlobalUnnamedAddr)
    initializer!(gv, constant)
    constant!(gv, true)
    linkage!(gv, LLVM.API.LLVMPrivateLinkage)

    return gv
end
function globalstring!(builder::IRBuilder, args...; kwargs...)
    mod = parent(parent(insert_block(builder)))
    globalstring!(mod, args...; kwargs...)
end

# with opaque pointers, a pointer to the string is the global itself, so this is identical
# to `globalstring!` (which is why LLVM 20 deprecated `LLVMBuildGlobalStringPtr`). only
# contexts with typed pointers need the GEP to get an `i8*`.
function globalstring_ptr!(args...; kwargs...)
    gv = globalstring!(args...; kwargs...)
    zero = LLVM.ConstantInt(LLVM.IntType(32), 0)
    indices = [zero, zero]
    const_inbounds_gep(global_value_type(gv), gv, indices)
end

isnull!(builder::IRBuilder, Val::Value, Name::AbstractString="") =
    Value(API.LLVMBuildIsNull(builder, Val, Name))

isnotnull!(builder::IRBuilder, Val::Value, Name::AbstractString="") =
    Value(API.LLVMBuildIsNotNull(builder, Val, Name))

function ptrdiff!(builder::IRBuilder, Ty::LLVMType, LHS::Value, RHS::Value,
                  Name::AbstractString="")
    Value(API.LLVMBuildPtrDiff2(builder, Ty, LHS, RHS, Name))
end

freeze!(builder::IRBuilder, Val::Value, Name::AbstractString="") =
    Instruction(API.LLVMBuildFreeze(builder, Val, Name))

function assume!(builder::IRBuilder, Cond::Value)
    ty = value_type(Cond)
    ty isa IntegerType && width(ty) == 1 ||
        throw(ArgumentError("The condition of an assumption must be an i1 value"))
    Instruction(API.LLVMExtraBuildAssumption(builder, Cond))
end

@specialize


## documentation of the instruction builders

# these functions build the instruction at the builder's position, and return it. as the
# builder folds operations on constants, the ones that compute values return a `Value`.
const _build_note = """
The builder folds operations on constants, so the result is a `Value`, not necessarily an
`Instruction`. `name` is the name of the result."""

for (f, inst) in [(:add!, "an `add`"), (:nswadd!, "an `add nsw`"), (:nuwadd!, "an `add nuw`"),
                  (:fadd!, "an `fadd`"), (:sub!, "a `sub`"), (:nswsub!, "a `sub nsw`"),
                  (:nuwsub!, "a `sub nuw`"), (:fsub!, "an `fsub`"), (:mul!, "a `mul`"),
                  (:nswmul!, "a `mul nsw`"), (:nuwmul!, "a `mul nuw`"), (:fmul!, "an `fmul`"),
                  (:udiv!, "a `udiv`"), (:exactudiv!, "a `udiv exact`"), (:sdiv!, "an `sdiv`"),
                  (:exactsdiv!, "an `sdiv exact`"), (:fdiv!, "an `fdiv`"),
                  (:urem!, "a `urem`"), (:srem!, "an `srem`"), (:frem!, "an `frem`"),
                  (:shl!, "a `shl`"), (:lshr!, "an `lshr`"), (:ashr!, "an `ashr`"),
                  (:and!, "an `and`"), (:or!, "an `or`"), (:xor!, "a `xor`")]
    doc = """
        $f(builder::IRBuilder, lhs::Value, rhs::Value, [name::AbstractString]) -> Value

    Build $inst instruction with operands `lhs` and `rhs`. $_build_note
    """
    # `add!` also adds passes to pass managers, so document this method only
    @eval @doc $doc $f(::IRBuilder, ::Value, ::Value)
end

for (f, inst) in [(:neg!, "`sub 0, val`"), (:nswneg!, "`sub nsw 0, val`"),
                  (:fneg!, "`fneg val`"), (:not!, "`xor val, -1`")]
    doc = """
        $f(builder::IRBuilder, val::Value, [name::AbstractString]) -> Value

    Build $inst. $_build_note
    """
    @eval @doc $doc $f
end

for (f, inst) in [(:trunc!, "a `trunc`"), (:zext!, "a `zext`"), (:sext!, "a `sext`"),
                  (:fptoui!, "an `fptoui`"), (:fptosi!, "an `fptosi`"),
                  (:uitofp!, "a `uitofp`"), (:sitofp!, "an `sitofp`"),
                  (:fptrunc!, "an `fptrunc`"), (:fpext!, "an `fpext`"),
                  (:ptrtoint!, "a `ptrtoint`"), (:inttoptr!, "an `inttoptr`"),
                  (:bitcast!, "a `bitcast`"), (:addrspacecast!, "an `addrspacecast`"),
                  (:zextorbitcast!, "a `zext` (or a `bitcast`, if the types have the same size)"),
                  (:sextorbitcast!, "a `sext` (or a `bitcast`, if the types have the same size)"),
                  (:truncorbitcast!, "a `trunc` (or a `bitcast`, if the types have the same size)"),
                  (:pointercast!, "the cast of a pointer to another pointer (`bitcast` or `addrspacecast`) or integer (`ptrtoint`)"),
                  (:fpcast!, "the cast of a floating-point value to another floating-point type (`fptrunc` or `fpext`)")]
    doc = """
        $f(builder::IRBuilder, val::Value, dest_type::LLVMType,
           [name::AbstractString]) -> Value

    Build $inst instruction that converts `val` to `dest_type`. $_build_note
    """
    @eval @doc $doc $f
end

"""
    binop!(builder::IRBuilder, opcode::LLVM.Opcode.T, lhs::Value, rhs::Value,
           [name::AbstractString]) -> Value

Build the binary instruction `opcode` (e.g., `LLVM.Opcode.Add`) with operands `lhs` and
`rhs`. $_build_note
"""
binop!

"""
    cast!(builder::IRBuilder, opcode::LLVM.Opcode.T, val::Value, dest_type::LLVMType,
          [name::AbstractString]) -> Value

Build the cast instruction `opcode` (e.g., `LLVM.Opcode.ZExt`) that converts `val` to
`dest_type`. $_build_note
"""
cast!

"""
    ret!(builder::IRBuilder) -> Instruction
    ret!(builder::IRBuilder, val::Value) -> Instruction
    ret!(builder::IRBuilder, vals::AbstractVector{<:Value}) -> Instruction

Build a `ret` instruction that returns nothing (from a `void` function), `val`, or the
aggregate of `vals` (from a function that returns a structure).
"""
ret!

"""
    br!(builder::IRBuilder, dest::BasicBlock) -> Instruction
    br!(builder::IRBuilder, cond::Value, then::BasicBlock, else::BasicBlock) -> Instruction

Build an unconditional `br` instruction to `dest`, or a conditional one that branches to
`then` if the `i1` value `cond` is true, and to `else` otherwise.
"""
br!

"""
    switch!(builder::IRBuilder, val::Value, default::BasicBlock, [num_cases=10])
        -> Instruction

Build a `switch` instruction on `val` that branches to `default` if none of its cases
match. Add cases to the `cases` view of the instruction; `num_cases` is only a hint of how
many there will be.
"""
switch!

"""
    indirectbr!(builder::IRBuilder, addr::Value, [num_dests=10]) -> Instruction

Build an `indirectbr` instruction that branches to the block address `addr`. Add the
possible destinations using `LLVM.API.LLVMAddDestination`; `num_dests` is only a hint of
how many there will be.
"""
indirectbr!

"""
    invoke!(builder::IRBuilder, fn_type::LLVMType, fn::Value, args::AbstractVector{<:Value},
            normal::BasicBlock, unwind::BasicBlock, [name::AbstractString]) -> Instruction

Build an `invoke` instruction that calls `fn`, of function type `fn_type`, with `args`, and
continues at `normal` when the call returns, or at `unwind` when it unwinds.
"""
invoke!

"""
    resume!(builder::IRBuilder, exn::Value) -> Instruction

Build a `resume` instruction that resumes propagating the exception `exn`.
"""
resume!

"""
    unreachable!(builder::IRBuilder) -> Instruction

Build an `unreachable` instruction.
"""
unreachable!

"""
    extract_element!(builder::IRBuilder, vec::Value, index::Value,
                     [name::AbstractString]) -> Value

Build an `extractelement` instruction that gets the element at the 0-based `index` of the
vector `vec`. $_build_note
"""
extract_element!

"""
    insert_element!(builder::IRBuilder, vec::Value, elt::Value, index::Value,
                    [name::AbstractString]) -> Value

Build an `insertelement` instruction that returns `vec` with the element at the 0-based
`index` replaced by `elt`. $_build_note
"""
insert_element!

"""
    shuffle_vector!(builder::IRBuilder, v1::Value, v2::Value, mask::Value,
                    [name::AbstractString]) -> Value

Build a `shufflevector` instruction that selects elements of `v1` and `v2` using the
constant vector `mask`. $_build_note
"""
shuffle_vector!

"""
    malloc!(builder::IRBuilder, type::LLVMType, [name::AbstractString]) -> Value
    array_malloc!(builder::IRBuilder, type::LLVMType, count::Value,
                  [name::AbstractString]) -> Value

Build a call to `malloc` that allocates memory for a value, or `count` values, of `type`.
"""
malloc!

@doc (@doc malloc!) array_malloc!

"""
    free!(builder::IRBuilder, ptr::Value) -> Instruction

Build a call to `free` that frees the memory at `ptr`.
"""
free!

"""
    memset!(builder::IRBuilder, ptr::Value, val::Value, len::Value; align=nothing)
        -> Instruction
    memset!(builder::IRBuilder, ptr::Value, val::Value, len::Value, align::Integer)
        -> Instruction

Build a call to `llvm.memset` that sets `len` bytes of memory at `ptr` to the byte `val`.

The alignment `align` is a guarantee about the address `ptr`, in bytes, which is added to
the call as an `align` attribute. By default (`align=nothing`), the call has no such
attribute, and doesn't assume anything about the alignment of `ptr`. The alignment can also
be passed positionally, in which case 0 means that it is unknown. Alignments are powers of 2
up to 2^31; other values (including a keyword alignment of 0) throw an `ArgumentError`.
"""
memset!

"""
    memcpy!(builder::IRBuilder, dst::Value, src::Value, size::Value;
            dst_align=nothing, src_align=nothing) -> Instruction
    memmove!(builder::IRBuilder, dst::Value, src::Value, size::Value;
             dst_align=nothing, src_align=nothing) -> Instruction
    memcpy!(builder::IRBuilder, dst::Value, dst_align::Integer, src::Value,
            src_align::Integer, size::Value) -> Instruction
    memmove!(builder::IRBuilder, dst::Value, dst_align::Integer, src::Value,
             src_align::Integer, size::Value) -> Instruction

Build a call to `llvm.memcpy` or `llvm.memmove` that copies `size` bytes from `src` to
`dst`. For `memcpy!`, the memory regions must not overlap.

The alignments `dst_align` and `src_align` are guarantees about the addresses `dst` and
`src`, in bytes, which are added to the call as `align` attributes. By default (`nothing`),
the call has no such attribute, and doesn't assume anything about the alignment of the
pointer. The alignments can also be passed positionally, in which case 0 means that an
alignment is unknown. Alignments are powers of 2 up to 2^31; other values (including a
keyword alignment of 0) throw an `ArgumentError`.
"""
memcpy!

@doc (@doc memcpy!) memmove!

"""
    lifetime_start!(builder::IRBuilder, ptr::Value) -> Instruction
    lifetime_end!(builder::IRBuilder, ptr::Value) -> Instruction

Build a call to `llvm.lifetime.start` or `llvm.lifetime.end`, which marks the start or end
of the lifetime of the `alloca` at `ptr`. The intrinsic is declared in the module of the
builder's insertion point if needed.

Since LLVM 22, the call only takes the pointer, which the verifier requires to be an
`alloca` or poison (or, since LLVM 23, the result of `llvm.structured.alloca`). Older
versions of LLVM also take the size of the object in bytes, which is derived from the
`alloca` and the data layout of the module, or -1 if it is not known.
"""
lifetime_start!

@doc (@doc lifetime_start!) lifetime_end!

"""
    alignment_assumption!(builder::IRBuilder, ptr::Value, align::Integer) -> Instruction

Build a call to `llvm.assume` with an `align` operand bundle, which tells LLVM that the
pointer `ptr` is aligned to `align` bytes, like C++'s `IRBuilder::CreateAlignmentAssumption`.
The intrinsic is declared in the module of the builder's insertion point if needed. The
alignment is passed as an `i64` since LLVM 23, and as an integer of the size of a pointer in
the module's data layout before.
"""
alignment_assumption!

"""
    intcast!(builder::IRBuilder, val::Value, dest_type::LLVMType, [name::AbstractString];
             signed=true) -> Value

Build the cast of an integer to another integer type: a `trunc`, or an extension that is a
`sext` for `signed` integers and a `zext` otherwise. $_build_note
"""
intcast!

"""
    gep!(builder::IRBuilder, type::LLVMType, ptr::Value, indices::AbstractVector{<:Value},
         [name::AbstractString]) -> Value
    inbounds_gep!(builder::IRBuilder, type::LLVMType, ptr::Value,
                  indices::AbstractVector{<:Value}, [name::AbstractString]) -> Value

Build a `getelementptr` (or `getelementptr inbounds`) instruction that computes the address
of an element of the value of `type` at `ptr`, using the 0-based `indices`. $_build_note
"""
gep!

@doc (@doc gep!) inbounds_gep!

"""
    struct_gep!(builder::IRBuilder, type::StructType, ptr::Value, index::Integer,
                [name::AbstractString]) -> Value

Build a `getelementptr inbounds` instruction that computes the address of the field with
the 0-based `index` of the structure of `type` at `ptr`. Like other indices that are part
of an instruction, `index` is 0-based as in textual IR, so the field of type
`type.elements[i]` has index `i - 1`. $_build_note
"""
struct_gep!

"""
    icmp!(builder::IRBuilder, predicate::LLVM.IntPredicate.T, lhs::Value, rhs::Value,
          [name::AbstractString]) -> Value
    fcmp!(builder::IRBuilder, predicate::LLVM.RealPredicate.T, lhs::Value, rhs::Value,
          [name::AbstractString]) -> Value

Build an `icmp` or `fcmp` instruction that compares `lhs` and `rhs` using `predicate`
(e.g., `LLVM.IntPredicate.EQ` or `LLVM.RealPredicate.OLT`). $_build_note
"""
icmp!

@doc (@doc icmp!) fcmp!

"""
    phi!(builder::IRBuilder, type::LLVMType, [name::AbstractString]) -> Instruction

Build a `phi` instruction of `type`. Add its incoming values using its `incoming` view,
e.g., `push!(phi.incoming, (val, block))`.
"""
phi!

"""
    select!(builder::IRBuilder, cond::Value, then::Value, else::Value,
            [name::AbstractString])
        -> Value

Build a `select` instruction that returns `then` if the `i1` value `cond` is true, and
`else` otherwise. $_build_note
"""
select!

"""
    call!(builder::IRBuilder, fn_type::LLVMType, fn::Value,
          [args::AbstractVector{<:Value}], [bundles], [name::AbstractString]) -> Instruction

Build a `call` instruction that calls `fn`, of function type `fn_type`, with `args`, and
the operand bundles `bundles` (a vector of `OperandBundle`s, or the operand bundles of
another call).
"""
call!

"""
    va_arg!(builder::IRBuilder, list::Value, type::LLVMType,
            [name::AbstractString]) -> Instruction

Build a `va_arg` instruction that gets the next argument of `type` from the variable
argument list `list`.
"""
va_arg!

"""
    landingpad!(builder::IRBuilder, type::LLVMType, personality::Value,
                num_clauses::Integer, [name::AbstractString]) -> Instruction

Build a `landingpad` instruction that returns a value of `type`, and make `personality` the
personality function of the function that the builder inserts into (its `personality`
property). Add the clauses of the landing pad using `LLVM.API.LLVMAddClause`; `num_clauses`
is only a hint of how many there will be.
"""
landingpad!

"""
    globalstring!(mod::LLVM.Module, str::AbstractString,
                  [name::AbstractString]; addrspace=nothing,
                  add_null=true) -> GlobalVariable
    globalstring!(builder::IRBuilder, str::AbstractString,
                  [name::AbstractString]; kwargs...)
        -> GlobalVariable

Create a private, constant global variable in `mod` (or the module that `builder` inserts
into) that holds the bytes of `str`, followed by a null byte if `add_null` is set, in the
address space `addrspace` (the data layout's default one for globals if `nothing`).
"""
globalstring!

"""
    globalstring_ptr!(args...; kwargs...) -> Constant

Like [`globalstring!`](@ref), but return a pointer to the first byte of the string: with
typed pointers, an `i8*` instead of a pointer to an array. With opaque pointers, that's the
global variable itself.
"""
globalstring_ptr!

"""
    isnull!(builder::IRBuilder, val::Value, [name::AbstractString]) -> Value
    isnotnull!(builder::IRBuilder, val::Value, [name::AbstractString]) -> Value

Build a comparison that checks whether `val` is, or isn't, null (or zero). $_build_note
"""
isnull!

@doc (@doc isnull!) isnotnull!

"""
    ptrdiff!(builder::IRBuilder, type::LLVMType, lhs::Value, rhs::Value,
             [name::AbstractString])
        -> Value

Build the computation of the number of elements of `type` between the pointers `lhs` and
`rhs`, i.e., their difference in bytes divided by the size of `type`. $_build_note
"""
ptrdiff!

"""
    freeze!(builder::IRBuilder, val::Value, [name::AbstractString]) -> Instruction

Build a `freeze` instruction, which returns `val` if it is not undef or poison, and an
arbitrary but fixed value of its type otherwise.
"""
freeze!

"""
    assume!(builder::IRBuilder, cond::Value) -> Instruction

Build a call to `llvm.assume`, which tells the optimizer that the `i1` value `cond` is
true (it is undefined behavior if it isn't). The intrinsic is declared in the module of the
builder's insertion point if needed.

When building an assumption in a custom pass, register it with the function's
[`AssumptionCache`](@ref) using `push!(ac, assume)`, so that other analyses can use it.
"""
assume!
