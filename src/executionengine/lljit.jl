"""
    LLJITBuilder()

Create a builder to customize the construction of an [`LLJIT`](@ref), e.g., using
[`target_machine_builder!`](@ref) or [`linking_layer_creator!`](@ref). The builder is consumed
when constructing the JIT; otherwise, it needs to be disposed of using `dispose` or the
do-block form, which do nothing once it has been consumed.
"""
mutable struct LLJITBuilder
    ref::API.LLVMOrcLLJITBuilderRef
    const library::Library
    roots::Vector{Any}
    owned::Bool

    function LLJITBuilder(ref::API.LLVMOrcLLJITBuilderRef, roots::Vector{Any};
                          library::Library=LLVM.library())
        ref == C_NULL && throw(UndefRefError())
        mark_alloc(new(ref, library, roots, true))
    end
end

argument_library(builder::LLJITBuilder) = builder.library
Base.unsafe_convert(::Type{API.LLVMOrcLLJITBuilderRef}, builder::LLJITBuilder) =
    check_owned(builder).ref

consume!(builder::LLJITBuilder) = consume_owned!(builder)

"""
    LLJIT

LLVM's standard ORC-based JIT, which compiles and links code on demand, i.e., when it is
looked up. It needs to be disposed of using `dispose`, or by using the do-block form of its
constructors.

# Properties

    jit.triple

The target triple that the JIT compiles code for. Modules added to the JIT should use it.

    jit.datalayout_string

The data layout that the JIT compiles code for, as a string. Modules added to the JIT
should use it (`mod.datalayout = jit.datalayout_string`). Use `DataLayout(jit)` to query
the layout.

    jit.global_prefix

The character that the JIT's target prepends to global symbols when mangling them (e.g.,
`'_'` on macOS), or `'\\0'` if there is none, as a `Cchar`.

    jit.execution_session

The [`ExecutionSession`](@ref) of a JIT, which manages its JITDylibs and symbol string pool.

    lljit.main_dylib

The main [`JITDylib`](@ref) of the JIT, which `lookup(lljit, name)` searches.

    lljit.ir_transform_layer

The [`IRTransformLayer`](@ref) of the JIT, which transforms IR modules before they are
compiled. Modules added with `add!` pass through this layer, as can modules emitted by a
materialization unit with [`emit!`](@ref). By default, it does not change modules; use
[`transform!`](@ref) to install a transformation.
"""
@checked mutable struct LLJIT
    ref::API.LLVMOrcLLJITRef
    library::Library
    roots::Vector{Any}  # Julia objects that LLVM holds on to, e.g., for callbacks
end
LLJIT(ref::API.LLVMOrcLLJITRef) = LLJIT(ref, library(), Any[])

argument_library(lljit::LLJIT) = lljit.library
@properties LLJIT

Base.unsafe_convert(::Type{API.LLVMOrcLLJITRef}, lljit::LLJIT) = mark_use(lljit).ref

LLJITBuilder() = LLJITBuilder(API.LLVMOrcCreateLLJITBuilder(), Any[])

LLJITBuilder(f::Core.Function) = with_disposal(f, LLJITBuilder())

dispose(builder::LLJITBuilder) = dispose_owned(API.LLVMOrcDisposeLLJITBuilder, builder)

"""
    target_machine_builder!(builder::LLJITBuilder, tmb::TargetMachineBuilder)

Use `tmb` to create the JIT's target machines, consuming it.
"""
function target_machine_builder!(builder::LLJITBuilder, tmb::TargetMachineBuilder)
    check_owned(builder)
    check_library(builder.library, tmb)
    API.LLVMOrcLLJITBuilderSetJITTargetMachineBuilder(builder, consume!(tmb))
    return
end

"""
    linking_layer_creator!(builder::LLJITBuilder, callback, ctx)

Install a raw LLVM object-layer-creator callback and context pointer.

!!! warning

    The callback must not throw a Julia exception. This low-level overload has
    no exception barrier, and LLVM's callback cannot report an error. Use the
    two-argument overload for a Julia callable.
"""
function linking_layer_creator!(builder::LLJITBuilder, callback, ctx)
    API.LLVMOrcLLJITBuilderSetObjectLinkingLayerCreator(builder, callback, ctx)
end

"""
    LLJIT(builder::LLJITBuilder)

Create an LLJIT as configured by `builder`, taking ownership of the builder.
"""
function LLJIT(builder::LLJITBuilder)
    for root in builder.roots
        root isa ObjectLinkingLayerCreator && (root.world = caller_world())
    end
    ref = Ref{API.LLVMOrcLLJITRef}()
    # LLVMOrcCreateLLJIT consumes the builder on both success and failure
    err = API.LLVMOrcCreateLLJIT(builder.library, ref, consume!(builder))
    @check builder.library err

    lljit = mark_alloc(LLJIT(ref[], builder.library, Any[]))
    for root in builder.roots
        if root isa ObjectLinkingLayerCreator && root.exception !== nothing
            err, bt = root.exception
            dispose(lljit)
            throw(CallbackException("object linking layer creator", err, bt))
        end
    end
    lljit
end

function dispose(lljit::LLJIT)
    mark_dispose(lljit) do lljit
        @check lljit.library API.LLVMOrcDisposeLLJIT(lljit)
    end
    empty!(lljit.roots)
    return
end

"""
    LLJIT(; tm::Union{Nothing,TargetMachine}=nothing)
    LLJIT(f; tm=nothing)

Create an LLJIT that compiles for the host, or for the target machine `tm`, taking
ownership of it. The do-block form disposes of the JIT after calling `f(lljit)`.
"""
function LLJIT(; tm::Union{Nothing, TargetMachine} = nothing)
    # the JIT uses the library of the target machine
    tm === nothing || return library!(() -> _LLJIT(tm), tm.library)
    _LLJIT(tm)
end

function _LLJIT(tm::Union{Nothing, TargetMachine})
    builder = LLJITBuilder()
    try
        tmb = tm === nothing ? TargetMachineBuilder() : TargetMachineBuilder(tm)
        target_machine_builder!(builder, tmb)
        LLJIT(builder)
    finally
        dispose(builder)    # does nothing once the JIT has consumed the builder
    end
end

LLJIT(f::Core.Function, args...; kwargs...) =
    with_disposal(f, LLJIT(args...; kwargs...))

function triple(lljit::LLJIT)
    cstr = API.LLVMOrcLLJITGetTripleString(lljit)
    Base.unsafe_string(cstr)
end

function datalayout_string(lljit::LLJIT)
    Base.unsafe_string(API.LLVMOrcLLJITGetDataLayoutStr(lljit))
end

@property LLJIT triple
@property LLJIT datalayout_string

function global_prefix(lljit::LLJIT)
    return API.LLVMOrcLLJITGetGlobalPrefix(lljit)
end

@property LLJIT global_prefix


# JuliaOJIT interface

"""
    JuliaOJIT()
    JuliaOJIT(f)

Get a handle to Julia's own JIT, e.g., to add code to it that can be called from Julia
code. The JIT is not owned by LLVM.jl, so disposing of the handle is a no-op.

Code is added to JITDylibs, which depend on the Julia version: on Julia 1.14 and later,
create one with [`JITDylib(jljit, name)`](@ref JITDylib(::JuliaOJIT, ::AbstractString)),
which creates a new JITDylib on every call; on older versions, use the single JITDylib that
is shared by all users of the JIT (`jljit.external_dylib`). Look up symbols in the JITDylib
that the code was added to, e.g., by choosing one at initialization and keeping it:

```julia
jd = if LLVM.supports_jit_dylib_creation(jljit)
    JITDylib(jljit, "MyPackage")
else
    jljit.external_dylib
end
```

Code that adds many independently generated modules, whose symbol names needn't be unique
across them (e.g., modules generated by Julia), can instead create a JITDylib per module on
Julia 1.14 and later, to avoid conflicting symbol definitions in a shared JITDylib. The
symbols of a created JITDylib aren't automatically available for symbol resolution by code
that Julia compiles (looking them up explicitly works): exported symbols that such code
must resolve (e.g., with `ccall("extern name", llvmcall, ...)`) belong in Julia's
`JuliaGlobals` JITDylib on Julia 1.14 and later
(`lookup_dylib(jljit.execution_session, "JuliaGlobals")`), and in `jljit.external_dylib`
before.

# Properties

    jljit.ir_compile_layer

The [`IRCompileLayer`](@ref) of Julia's JIT, which compiles IR modules.

    jljit.external_dylib

The JITDylib that is shared by all users of Julia's JIT, whose symbols are visible to
Julia code. Only available before Julia 1.14; see above for what to use on newer versions.
"""
@checked mutable struct JuliaOJIT
    ref::API.JuliaOJITRef
end
@properties JuliaOJIT

argument_library(::JuliaOJIT) = julia_library

Base.unsafe_convert(::Type{API.JuliaOJITRef}, jljit::JuliaOJIT) = jljit.ref

function JuliaOJIT()
    check_julia_library("JuliaOJIT")
    JuliaOJIT(API.JLJITGetJuliaOJIT())
end

function triple(jljit::JuliaOJIT)
    cstr = API.JLJITGetTripleString(jljit)
    Base.unsafe_string(cstr)
end

function datalayout_string(jljit::JuliaOJIT)
    Base.unsafe_string(API.JLJITGetDataLayoutString(jljit))
end

@property JuliaOJIT triple
@property JuliaOJIT datalayout_string

function global_prefix(jljit::JuliaOJIT)
    return API.JLJITGetGlobalPrefix(jljit)
end

@property JuliaOJIT global_prefix

function dispose(jljit::JuliaOJIT)
    # don't dispose of the Julia JIT
    return nothing
end

JuliaOJIT(f::Core.Function) =
    with_disposal(f, JuliaOJIT())


"""
    DataLayout(jit::Union{LLJIT,JuliaOJIT})

Create a data layout from the one that `jit` compiles code for, e.g., to query the sizes
of types.

This object needs to be disposed of using [`dispose`](@ref), or by using the do-block form.
"""
DataLayout(jit::Union{LLJIT,JuliaOJIT}) =
    library!(() -> DataLayout(jit.datalayout_string), argument_library(jit))
