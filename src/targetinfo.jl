# Custom TargetTransformInfo
#
# Abstract type + query function declarations, plus the @cfunction trampolines
# that let passes reach those methods through the C API. Subtypes override
# only the queries they care about; anything they don't override is not wired
# up on the C side and LLVM's `TargetTransformInfoImplBase` handles it.

@public AbstractTargetTransformInfo

# The query methods below are meant to be overridden on subtypes.
@public flat_address_space, has_branch_divergence, is_single_threaded,
        is_noop_addr_space_cast, is_valid_addr_space_cast, addrspaces_may_alias,
        can_have_non_undef_global_initializer_in_address_space,
        is_source_of_divergence, is_always_uniform,
        get_assumed_addr_space, get_predicated_addr_space,
        rewrite_intrinsic_with_address_space, collect_flat_address_operands

"""
    abstract type AbstractTargetTransformInfo

Subtype this to supply a custom `TargetTransformInfo` to pass pipelines that
would otherwise see only LLVM's conservative baseline.

Most LLVM back-ends (host CPU, NVPTX, AMDGPU) carry their own TTI through a
`TargetMachine`; callers that already have one and pass it to
[`run!`](@ref) don't need this. The feature is aimed at **out-of-tree
back-ends not linked into libLLVM** (e.g. Metal) and at tooling that runs
passes without a `TargetMachine` at all. In those pipelines, the baseline TTI
reports no flat address space, no branch divergence, etc., and TTI-sensitive
passes such as `InferAddressSpacesPass` or `UniformityAnalysis` silently
no-op.

Subtypes override only the queries they care about; any query left
un-overridden is handled by LLVM's `TargetTransformInfoImplBase`.
For a query receiving `Value`, provide a method accepting `Value` whenever adding
specialized methods: an installed callback can receive any value kind.

Attach an instance with [`target_transform_info!`](@ref); attaching `nothing`
reverts to LLVM's native TTI. When a `TargetMachine` is also supplied to
[`run!`](@ref), a custom TTI takes precedence.

Exceptions from overridden queries are captured, LLVM receives a conservative
answer, and the exception is rethrown as a `PassException` after the pass
pipeline returns.

The queries receive address spaces and intrinsic IDs as `UInt`s, and return address
spaces as integers, or `nothing` for none.

Overridable queries:

- Target-level knobs: [`flat_address_space`](@ref),
  [`has_branch_divergence`](@ref), [`is_single_threaded`](@ref).
- Address-space predicates: [`is_noop_addr_space_cast`](@ref),
  [`is_valid_addr_space_cast`](@ref), [`addrspaces_may_alias`](@ref),
  [`can_have_non_undef_global_initializer_in_address_space`](@ref).
- Per-`Value` queries: [`is_source_of_divergence`](@ref),
  [`is_always_uniform`](@ref), [`get_assumed_addr_space`](@ref),
  [`get_predicated_addr_space`](@ref).
- Intrinsic hooks: [`rewrite_intrinsic_with_address_space`](@ref),
  [`collect_flat_address_operands`](@ref).
"""
abstract type AbstractTargetTransformInfo end

"""
    flat_address_space(tti::AbstractTargetTransformInfo) -> Union{Integer,Nothing}

Address space the target treats as "flat" / generic, or `nothing` if there is none.
Required — alongside [`is_noop_addr_space_cast`](@ref) — for `InferAddressSpacesPass` to
fold `addrspacecast`s. If not defined, LLVM reports no flat AS.
"""
function flat_address_space end

"""
    has_branch_divergence(tti::AbstractTargetTransformInfo) -> Bool

Whether the target can produce divergent control flow. Enables
divergence-aware passes (`SimplifyCFG`, loop analyses) when true. If not
defined, falls back to LLVM's baseline.
"""
function has_branch_divergence end

"""
    is_single_threaded(tti::AbstractTargetTransformInfo) -> Bool

Whether the target is single-threaded. A few passes skip concurrency-related
transformations when true. If not defined, falls back to LLVM's baseline
(which consults the module's `"single-thread"` flag).
"""
function is_single_threaded end

"""
    is_noop_addr_space_cast(tti::AbstractTargetTransformInfo,
                            from::Unsigned, to::Unsigned) -> Bool

Whether an `addrspacecast` from `from` to `to` is a noop at runtime. If not
defined, falls back to LLVM's baseline.
"""
function is_noop_addr_space_cast end

"""
    is_valid_addr_space_cast(tti::AbstractTargetTransformInfo,
                             from::Unsigned, to::Unsigned) -> Bool

Whether an `addrspacecast` from `from` to `to` is permitted. If not defined,
falls back to LLVM's baseline.
"""
function is_valid_addr_space_cast end

"""
    addrspaces_may_alias(tti::AbstractTargetTransformInfo,
                         as0::Unsigned, as1::Unsigned) -> Bool

Whether pointers in address spaces `as0` and `as1` may alias. If not defined,
falls back to LLVM's (conservative) baseline.
"""
function addrspaces_may_alias end

"""
    can_have_non_undef_global_initializer_in_address_space(
        tti::AbstractTargetTransformInfo, as::Unsigned) -> Bool

Whether globals in address space `as` may have non-`undef` initializers. If
not defined, falls back to LLVM's baseline (which consults
`DataLayout::isNonIntegralAddressSpace`).
"""
function can_have_non_undef_global_initializer_in_address_space end

"""
    is_source_of_divergence(tti::AbstractTargetTransformInfo, v::Value) -> Bool

Whether `v` is a source of divergence. Consulted by `UniformityAnalysis`. If
not defined, falls back to LLVM's baseline.
"""
function is_source_of_divergence end

"""
    is_always_uniform(tti::AbstractTargetTransformInfo, v::Value) -> Bool

Whether `v` is known to hold the same value across all threads. Consulted by
`UniformityAnalysis`. If not defined, falls back to LLVM's baseline.
"""
function is_always_uniform end

"""
    get_assumed_addr_space(tti::AbstractTargetTransformInfo, v::Value)
        -> Union{Integer,Nothing}

Address space statically known to hold for `v`, or `nothing` for "no assumption". If not
defined, falls back to LLVM's baseline.
"""
function get_assumed_addr_space end

"""
    get_predicated_addr_space(tti::AbstractTargetTransformInfo, cond::Value)
        -> Union{Tuple{Value,Integer},Nothing}

Given the condition `cond` of an `llvm.assume`, return a `(ptr, as)` tuple if the
condition implies that the pointer `ptr` is in address space `as` (e.g., when `cond` is a
call to an intrinsic that checks the address space of `ptr`), or `nothing` otherwise. If
not defined, falls back to LLVM's baseline.
"""
function get_predicated_addr_space end

"""
    rewrite_intrinsic_with_address_space(tti::AbstractTargetTransformInfo,
        ii::Value, old::Value, new::Value) -> Union{Value,Nothing}

Rewrite an intrinsic call `ii` after its pointer operand `old` has been
replaced by `new` (in a different address space). Return the rewritten value,
or `nothing` to keep the existing call. If not defined, falls back to LLVM's
baseline.
"""
function rewrite_intrinsic_with_address_space end

"""
    collect_flat_address_operands(tti::AbstractTargetTransformInfo, iid::Unsigned)
        -> AbstractVector{<:Integer}

Positions of the arguments of calls to intrinsic `iid` that are flat-address-space
pointers, numbered from 1 like `call.arguments`. The underlying C API supports at most 32
entries; returning more throws an error. If not defined, falls back to LLVM's baseline.
"""
function collect_flat_address_operands end

# Mutable shim that holds the `AbstractTargetTransformInfo` alongside any
# caught exception. A pointer to this object is passed to C as the `UserData`
# for every callback, and the trampolines unwrap it to dispatch.
mutable struct CustomTTIState
    tti::AbstractTargetTransformInfo
    exception::Union{Nothing,Tuple{Any,Vector}}
    world::UInt  # the world that the callbacks run in (see `caller_world`)
    CustomTTIState(tti) = new(tti, nothing, caller_world())
end

# address spaces are passed to LLVM as unsigned 32-bit integers, with all ones meaning none,
# but pointer types only have 24 bits for them
function addrspace_result(as)
    as === nothing && return typemax(Cuint)
    as isa Integer && 0 <= as < 2^24 ||
        throw(ArgumentError("address spaces must be integers between 0 and $(2^24 - 1), or nothing for none, got $(repr(as))"))
    return Cuint(as)
end

# hooks whose results need converting are called together with that conversion, which can
# call methods of the result's type (e.g., of an `Integer` or an `AbstractVector`), so that
# those are looked up in the world of the callbacks too
assumed_addr_space(tti, val) = addrspace_result(get_assumed_addr_space(tti, val))

function predicated_addr_space(tti, val)
    result = get_predicated_addr_space(tti, val)
    result === nothing && return nothing
    pred, as = result::Tuple{Value,Any}
    return pred, addrspace_result(as::Integer)
end

# the 0-based positions of the operands that `collect_flat_address_operands` returns
function flat_address_operands(tti, iid, max_count)
    ops = collect_flat_address_operands(tti, iid)::AbstractVector
    n = length(ops)
    n <= max_count ||
        throw(ArgumentError("collect_flat_address_operands returned $n operands, but at most $max_count are supported"))
    positions = Vector{Cint}(undef, n)
    for (i, op) in enumerate(ops)
        op isa Integer && 1 <= op && op - 1 <= typemax(Cint) ||
            throw(ArgumentError("collect_flat_address_operands must return 1-based argument positions, got $(repr(op))"))
        positions[i] = op - 1
    end
    return positions
end

# Each trampoline is a top-level (non-closure) function so it can be
# `@cfunction`'d. They swallow exceptions and record them on the state —
# LLVM must not see a Julia exception unwind into C.

function custom_tti_is_noop_addr_space_cast_callback(from::Cuint, to::Cuint,
                                                     ud::Ptr{Cvoid})::API.LLVMBool
    state = Base.unsafe_pointer_to_objref(ud)::CustomTTIState
    state.exception === nothing || return false
    try
        return invoke_callback(state.world, is_noop_addr_space_cast, state.tti,
                               UInt(from), UInt(to))::Bool
    catch err
        _capture_callback_exception!(state, err)
        return false
    end
end

function custom_tti_is_valid_addr_space_cast_callback(from::Cuint, to::Cuint,
                                                      ud::Ptr{Cvoid})::API.LLVMBool
    state = Base.unsafe_pointer_to_objref(ud)::CustomTTIState
    state.exception === nothing || return false
    try
        return invoke_callback(state.world, is_valid_addr_space_cast, state.tti,
                               UInt(from), UInt(to))::Bool
    catch err
        _capture_callback_exception!(state, err)
        return false
    end
end

function custom_tti_addrspaces_may_alias_callback(as0::Cuint, as1::Cuint,
                                                  ud::Ptr{Cvoid})::API.LLVMBool
    state = Base.unsafe_pointer_to_objref(ud)::CustomTTIState
    state.exception === nothing || return true
    try
        return invoke_callback(state.world, addrspaces_may_alias, state.tti,
                               UInt(as0), UInt(as1))::Bool
    catch err
        # Conservative default on exception: may alias. Matches LLVM's BaseT
        # and avoids the risk of incorrect optimization on partially-transformed
        # IR before the captured exception is re-raised.
        _capture_callback_exception!(state, err)
        return true
    end
end

function custom_tti_can_have_global_initializer_in_as_callback(as::Cuint,
                                                               ud::Ptr{Cvoid})::API.LLVMBool
    state = Base.unsafe_pointer_to_objref(ud)::CustomTTIState
    state.exception === nothing || return false
    try
        return invoke_callback(
                   state.world, can_have_non_undef_global_initializer_in_address_space,
                   state.tti, UInt(as))::Bool
    catch err
        _capture_callback_exception!(state, err)
        return false
    end
end

function custom_tti_is_source_of_divergence_callback(ref::API.LLVMValueRef,
                                                     ud::Ptr{Cvoid})::API.LLVMBool
    state = Base.unsafe_pointer_to_objref(ud)::CustomTTIState
    state.exception === nothing || return true
    try
        return invoke_callback(state.world, is_source_of_divergence, state.tti,
                               Value(ref))::Bool
    catch err
        _capture_callback_exception!(state, err)
        # Treat the value as divergent until the pipeline returns and reports
        # the callback failure. Assuming uniformity could enable an unsound
        # transformation after the callback has already failed.
        return true
    end
end

function custom_tti_is_always_uniform_callback(ref::API.LLVMValueRef,
                                               ud::Ptr{Cvoid})::API.LLVMBool
    state = Base.unsafe_pointer_to_objref(ud)::CustomTTIState
    state.exception === nothing || return false
    try
        return invoke_callback(state.world, is_always_uniform, state.tti,
                               Value(ref))::Bool
    catch err
        _capture_callback_exception!(state, err)
        return false
    end
end

function custom_tti_get_assumed_address_space_callback(ref::API.LLVMValueRef,
                                                       ud::Ptr{Cvoid})::Cuint
    state = Base.unsafe_pointer_to_objref(ud)::CustomTTIState
    state.exception === nothing || return typemax(Cuint)
    try
        return invoke_callback(state.world, assumed_addr_space, state.tti,
                               Value(ref))::Cuint
    catch err
        _capture_callback_exception!(state, err)
        return typemax(Cuint)
    end
end

function custom_tti_get_predicated_address_space_callback(
        ref::API.LLVMValueRef,
        out_predicate::Ptr{API.LLVMValueRef},
        ud::Ptr{Cvoid})::Cuint
    state = Base.unsafe_pointer_to_objref(ud)::CustomTTIState
    if state.exception !== nothing
        unsafe_store!(out_predicate, API.LLVMValueRef(C_NULL))
        return typemax(Cuint)
    end
    try
        result = invoke_callback(state.world, predicated_addr_space, state.tti, Value(ref))
        if result === nothing
            unsafe_store!(out_predicate, API.LLVMValueRef(C_NULL))
            return typemax(Cuint)
        end
        pred, as = result::Tuple{Value,Cuint}
        unsafe_store!(out_predicate, Base.unsafe_convert(API.LLVMValueRef, pred))
        return as
    catch err
        _capture_callback_exception!(state, err)
        unsafe_store!(out_predicate, API.LLVMValueRef(C_NULL))
        return typemax(Cuint)
    end
end

function custom_tti_rewrite_intrinsic_with_as_callback(
        ii::API.LLVMValueRef, old::API.LLVMValueRef, new::API.LLVMValueRef,
        ud::Ptr{Cvoid})::API.LLVMValueRef
    state = Base.unsafe_pointer_to_objref(ud)::CustomTTIState
    state.exception === nothing || return API.LLVMValueRef(C_NULL)
    try
        result = invoke_callback(state.world, rewrite_intrinsic_with_address_space,
                                 state.tti, Value(ii), Value(old), Value(new))
        result === nothing && return API.LLVMValueRef(C_NULL)
        return Base.unsafe_convert(API.LLVMValueRef, result::Value)
    catch err
        _capture_callback_exception!(state, err)
        return API.LLVMValueRef(C_NULL)
    end
end

function custom_tti_collect_flat_address_operands_callback(
        iid::Cuint, out_ops::Ptr{Cint},
        max_count::Cuint, out_count::Ptr{Cuint},
        ud::Ptr{Cvoid})::API.LLVMBool
    state = Base.unsafe_pointer_to_objref(ud)::CustomTTIState
    if state.exception !== nothing
        unsafe_store!(out_count, Cuint(0))
        return false
    end
    try
        positions = invoke_callback(state.world, flat_address_operands, state.tti,
                                    UInt(iid), max_count)::Vector{Cint}
        for (i, position) in enumerate(positions)
            unsafe_store!(out_ops, position, i)
        end
        unsafe_store!(out_count, Cuint(length(positions)))
        return !isempty(positions)
    catch err
        _capture_callback_exception!(state, err)
        unsafe_store!(out_count, Cuint(0))
        return false
    end
end

# Allocate an `LLVMTTIOptionsRef` populated from the TTI object, along with
# the `CustomTTIState` that backs its `UserData` pointer. The caller owns both:
# `state` must stay GC-rooted for the duration of the pipeline run, and `opts`
# must be freed with `API.LLVMDisposeTTIOptions` afterwards.
function build_custom_tti_options(tti::AbstractTargetTransformInfo)
    state = CustomTTIState(tti)
    ud = Ref(state)

    T = typeof(tti)

    # whether the subtype overrides a hook, i.e., has a method that can be called with the
    # arguments that the callbacks pass: integers as `UInt`, and values as their
    # concrete wrapper type (so look for any method that accepts some `Value`). that is
    # checked in the world that the callbacks run in, unlike `methods`, which looks at the
    # latest world.
    overrides(f, argtypes...) =
        !isempty(Base._methods(f, Tuple{T, argtypes...}, -1, state.world))

    # Scalar fields: only set when the subtype has an override. Unset fields
    # leave LLVM's `TargetTransformInfoImplBase` to answer the query. They're queried
    # before allocating the options, so that an exception doesn't leak them.
    flat_as = overrides(flat_address_space) ?
        addrspace_result(flat_address_space(tti)) : nothing
    divergence = overrides(has_branch_divergence) ?
        has_branch_divergence(tti)::Bool : nothing
    single_threaded = overrides(is_single_threaded) ?
        is_single_threaded(tti)::Bool : nothing

    for hook in (is_source_of_divergence, is_always_uniform,
                 get_assumed_addr_space, get_predicated_addr_space)
        if overrides(hook, Value) && !hasmethod(hook, Tuple{T,Value}; world=state.world)
            throw(ArgumentError("$(nameof(hook)) needs a fallback method for Value"))
        end
    end
    if overrides(rewrite_intrinsic_with_address_space, Value, Value, Value) &&
       !hasmethod(rewrite_intrinsic_with_address_space, Tuple{T,Value,Value,Value};
                  world=state.world)
        throw(ArgumentError("rewrite_intrinsic_with_address_space needs a fallback method for Value arguments"))
    end

    opts = API.LLVMCreateTTIOptions()
    flat_as === nothing || API.LLVMTTIOptionsSetFlatAddressSpace(opts, flat_as)
    divergence === nothing || API.LLVMTTIOptionsSetHasBranchDivergence(opts, divergence)
    single_threaded === nothing ||
        API.LLVMTTIOptionsSetIsSingleThreaded(opts, single_threaded)

    # Callbacks: install the @cfunction trampoline only when a concrete
    # override exists for this subtype.
    if overrides(is_noop_addr_space_cast, UInt, UInt)
        cb = @cfunction(custom_tti_is_noop_addr_space_cast_callback,
                        API.LLVMBool, (Cuint, Cuint, Ptr{Cvoid}))
        API.LLVMTTIOptionsSetIsNoopAddrSpaceCast(opts, cb, ud)
    end
    if overrides(is_valid_addr_space_cast, UInt, UInt)
        cb = @cfunction(custom_tti_is_valid_addr_space_cast_callback,
                        API.LLVMBool, (Cuint, Cuint, Ptr{Cvoid}))
        API.LLVMTTIOptionsSetIsValidAddrSpaceCast(opts, cb, ud)
    end
    if overrides(addrspaces_may_alias, UInt, UInt)
        cb = @cfunction(custom_tti_addrspaces_may_alias_callback,
                        API.LLVMBool, (Cuint, Cuint, Ptr{Cvoid}))
        API.LLVMTTIOptionsSetAddrSpacesMayAlias(opts, cb, ud)
    end
    if overrides(can_have_non_undef_global_initializer_in_address_space,
                 UInt)
        cb = @cfunction(custom_tti_can_have_global_initializer_in_as_callback,
                        API.LLVMBool, (Cuint, Ptr{Cvoid}))
        API.LLVMTTIOptionsSetCanHaveGlobalInitializerInAS(opts, cb, ud)
    end
    if overrides(is_source_of_divergence, Value)
        cb = @cfunction(custom_tti_is_source_of_divergence_callback,
                        API.LLVMBool, (API.LLVMValueRef, Ptr{Cvoid}))
        API.LLVMTTIOptionsSetIsSourceOfDivergence(opts, cb, ud)
    end
    if overrides(is_always_uniform, Value)
        cb = @cfunction(custom_tti_is_always_uniform_callback,
                        API.LLVMBool, (API.LLVMValueRef, Ptr{Cvoid}))
        API.LLVMTTIOptionsSetIsAlwaysUniform(opts, cb, ud)
    end
    if overrides(get_assumed_addr_space, Value)
        cb = @cfunction(custom_tti_get_assumed_address_space_callback,
                        Cuint, (API.LLVMValueRef, Ptr{Cvoid}))
        API.LLVMTTIOptionsSetGetAssumedAddressSpace(opts, cb, ud)
    end
    if overrides(get_predicated_addr_space, Value)
        cb = @cfunction(custom_tti_get_predicated_address_space_callback,
                        Cuint, (API.LLVMValueRef, Ptr{API.LLVMValueRef}, Ptr{Cvoid}))
        API.LLVMTTIOptionsSetGetPredicatedAddressSpace(opts, cb, ud)
    end
    if overrides(rewrite_intrinsic_with_address_space,
                 Value, Value, Value)
        cb = @cfunction(custom_tti_rewrite_intrinsic_with_as_callback,
                        API.LLVMValueRef,
                        (API.LLVMValueRef, API.LLVMValueRef, API.LLVMValueRef, Ptr{Cvoid}))
        API.LLVMTTIOptionsSetRewriteIntrinsicWithAS(opts, cb, ud)
    end
    if overrides(collect_flat_address_operands, UInt)
        cb = @cfunction(custom_tti_collect_flat_address_operands_callback,
                        API.LLVMBool,
                        (Cuint, Ptr{Cint}, Cuint, Ptr{Cuint}, Ptr{Cvoid}))
        API.LLVMTTIOptionsSetCollectFlatAddressOperands(opts, cb, ud)
    end

    return state, opts
end
