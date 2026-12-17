# Contexts are execution states for the core LLVM IR system.

@vocabulary IR Context, dispose

"""
    LLVM.Context

Execution state for the core LLVM IR system. Created by calling the `Context()` constructor,
and should be disposed of.

Most types are tied to a context instance. Multiple contexts can exist simultaneously. A
single context is not thread safe. However, different contexts can execute on different
threads simultaneously.

# Properties

    ctx.library

The [`LLVM.Library`](@ref) that the context belongs to, as do the objects in it.

    ctx.types

The named types of the context, as a view that supports looking up a type by its name
(`haskey`, `get` and indexing). LLVM does not support iterating these types, so the view
is not a collection.
"""
@checked struct Context
    ref::API.LLVMContextRef
    library::Library
end
@properties Context

# wrap a handle of the current library
Context(ref::API.LLVMContextRef) = Context(ref, library())

argument_library(ctx::Context) = ctx.library

Base.unsafe_convert(::Type{API.LLVMContextRef}, ctx::Context) = mark_use(ctx).ref

"""
    LLVM.Context(; opaque_pointers=nothing, library=LLVM.library())

Create a new LLVM context, and make it the active context (see [`context`](@ref)). If
`opaque_pointers` is `true`, the context will use opaque pointers instead of typed pointers
(if suppoprted). Otherwise the behavior of the context depends on the LLVM version.

The context belongs to `library` (an [`LLVM.Library`](@ref) or the name of one). The
do-block form `Context(...) do ctx ... end` also makes that library the current one (see
[`LLVM.library!`](@ref)), which is required for using a context that does not belong to the
current library.

This object needs to be disposed of using [`dispose(::Context)`](@ref).
"""
function Context(; opaque_pointers::Union{Nothing,Bool}=nothing,
                 library::Union{Nothing,Library,Symbol}=nothing)
    lib = resolve_library(library)
    if lib.version >= v"17"
        opaque_pointers === false && throw(ArgumentError("LLVM >=17 does not support typed pointers"))
    end
    ctx = mark_alloc(Context(API.LLVMContextCreate(lib), lib))
    memcheck_register_context(ctx, ctx)
    if opaque_pointers !== nothing
        opaque_pointers!(ctx, opaque_pointers)
    end
    _install_handlers(ctx)
    activate(ctx)
    ctx
end

# memcheck: the objects that own the contexts that LLVM.jl created, by their handle. the
# modules in such a context are owned by that object, as disposing of it ends their
# lifetime: a `Context` frees them, while a `ThreadSafeContext` may do so (when it holds the
# last reference to its context), so modules of its context can't be used afterwards.
const memcheck_contexts = Dict{API.LLVMContextRef,Any}()

function memcheck_register_context(ctx::Context, owner)
    @static if memcheck_enabled
        @lock memcheck_lock memcheck_contexts[ctx.ref] = owner
    end
    return
end

function memcheck_unregister_context(ctx::Context, owner)
    @static if memcheck_enabled
        @lock memcheck_lock begin
            if get(memcheck_contexts, ctx.ref, nothing) === owner
                delete!(memcheck_contexts, ctx.ref)
            end
        end
    end
    return
end

memcheck_context_owner(ref::API.LLVMContextRef) =
    @lock memcheck_lock get(memcheck_contexts, ref, nothing)

# whether a context being disposed should be leaked instead of freed. this is the case
# when an exception is in flight (i.e., when disposing from a `finally` block during
# unwinding): the exception, or test machinery recording it, may have captured objects
# from this context and will only display them after the context has been disposed,
# which would crash the process.
leak_context() = !isempty(current_exceptions())

"""
    dispose(ctx::Context)

Dispose of the context, releasing all resources associated with it, including the modules
that are still part of it, which don't need to be disposed of separately. Neither the
context nor its modules should be used after this operation.

If an exception is in flight (e.g., when the context is disposed of by a `finally` block
during stack unwinding), the context is popped from the context stack but intentionally
leaked instead of freed. This keeps any values captured by the exception valid, so that
error reporting does not crash the process.
"""
function dispose(ctx::Context)
    deactivate(ctx)
    memcheck_unregister_context(ctx, ctx)
    leak = leak_context()
    leak || _remove_handlers(ctx)
    # in the leak path we still record the dispose in memcheck bookkeeping,
    # just without actually freeing, so report_leaks stays quiet and any real
    # missing dispose still stands out.
    mark_dispose(leak ? Returns(nothing) : API.LLVMContextDispose, ctx)
end

function Context(f::Core.Function; library::Union{Nothing,Library,Symbol}=nothing,
                 kwargs...)
    lib = resolve_library(library)
    library!(lib) do
        with_disposal(f, Context(; library=lib, kwargs...))
    end
end

function adopt(ctx::Context)
    mark_adopt(ctx)
    memcheck_register_context(ctx, ctx)
    return ctx
end

function Base.show(io::IO, ctx::Context)
    @printf(io, "LLVM.Context(%p", ctx.ref)
    ctx.library === library() || print(io, ", library=:", ctx.library.name)
    if ctx.library.version < v"17"
        # migration to opaque pointers
        print(io, ", ", supports_typed_pointers(ctx) ? "typed ptrs" : "opaque ptrs")
    end
    print(io, ")")
end

@noinline throw_typedpointererror() =
    error("""Typed pointers are not supported.

             You are invoking an API without specifying the pointer type, but this LLVM context
             uses opaque pointers. You should either pass the element type of the pointer as an
             argument, or use an environment that sypports typed pointers.""")


## opaque pointer handling

@vocabulary IR supports_typed_pointers

"""
    supports_typed_pointers()

Check whether the current context supports typed pointers.
"""
supports_typed_pointers() = supports_typed_pointers(context())

supports_typed_pointers(ctx::Context) =
    !atleast(17, ctx.library) && Bool(API.LLVMContextSupportsTypedPointers(ctx))

function opaque_pointers!(ctx::Context, opaque_pointers::Bool)
    if atleast(17, ctx.library)
        opaque_pointers || error("LLVM >=17 does not support typed pointers")
    else
        API.LLVMContextSetOpaquePointers(ctx, opaque_pointers)
    end
end


## wrapper exception type

@vocabulary IR LLVMException

"""
    LLVMException

Exception type for errors reported by the LLVM API.
"""
struct LLVMException <: Exception
    info::String
end

function Base.showerror(io::IO, err::LLVMException)
    @printf(io, "LLVM error: %s", err.info)
end


## diagnostic handling

@checked struct DiagnosticInfo
    ref::API.LLVMDiagnosticInfoRef
end

Base.unsafe_convert(::Type{API.LLVMDiagnosticInfoRef}, di::DiagnosticInfo) = di.ref

severity(di::DiagnosticInfo) = API.LLVMGetDiagInfoSeverity(di)
message(di::DiagnosticInfo) = unsafe_message(API.LLVMGetDiagInfoDescription(di))

function handle_diagnostic(diag_ref::API.LLVMDiagnosticInfoRef, args::Ptr{Cvoid})
    state = Base.unsafe_pointer_to_objref(args)::DiagnosticState
    try
        library!(() -> process_diagnostic(state, diag_ref), state.library)
    catch
        # Diagnostic callbacks have no error return and must never unwind
        # through their C++ caller, including when logging itself fails.
    end

    return nothing
end

function process_diagnostic(state, diag_ref::API.LLVMDiagnosticInfoRef)
    di = DiagnosticInfo(diag_ref)
    sev = severity(di)
    msg = message(di)

    if sev == API.LLVMDSError
        state.error === nothing && (state.error = msg)
    elseif sev == API.LLVMDSWarning
        warnings = state.warnings
        if warnings === nothing
            @warn msg
        else
            push!(warnings, msg)
        end
    elseif sev == API.LLVMDSRemark && (callback = state.remark_callback) !== nothing
        remark = Remark(di)
        if remark === nothing
            @debug msg
        elseif state.remark_exception === nothing
            try
                call_remark_callback(callback, remark)
            catch err
                state.remark_exception = (err, catch_backtrace())
            end
        end
    elseif sev == API.LLVMDSRemark || sev == API.LLVMDSNote
        @debug msg
    else
        state.error === nothing &&
            (state.error = "unknown diagnostic severity level $sev")
    end
    return nothing
end

# the function that a pass builder calls with the optimization remarks that its passes emit
# (see `PassBuilder`), and a C function pointer that calls it, which is created where the
# type of the function is known. calling it through that pointer does not need dynamic
# dispatch, which executables that juliac trims cannot do. the constructor is defined
# after `Remark` (in passes.jl), as the pointer's argument types need to be concrete.
struct RemarkCallback
    f::Any
    ptr::Ptr{Cvoid}
end

invoke_remark_callback(f, remark) = (f(remark::Remark); nothing)

mutable struct DiagnosticState
    # diagnostics are reported while the library of the context runs, which may not be the
    # current library (e.g., when operating on a module outside of its context's scope)
    library::Library

    error::Union{Nothing,String}

    # a callback for optimization remarks, while a pass builder that collects them runs,
    # and the exception that it threw
    remark_callback::Union{Nothing,RemarkCallback}
    remark_exception::Union{Nothing,Tuple{Any,Vector}}

    # where warnings are collected instead of being logged (see `collect_warnings!`)
    warnings::Union{Nothing,Vector{String}}

    DiagnosticState(library) = new(library, nothing, nothing, nothing, nothing)
end

# contexts are created and disposed concurrently, e.g., by generated functions that build
# IR while inference runs on multiple threads, so the registry needs to be locked. the lock
# must not switch tasks when it is contended: that is not allowed in generated functions,
# and on Julia 1.10 and 1.11 GPUCompiler uses contexts while holding Julia's codegen lock,
# a runtime lock whose task must not switch (if it resumes on another thread, the runtime's
# per-thread lists of held locks get corrupted).
const DIAGNOSTIC_STATES = Dict{API.LLVMContextRef,DiagnosticState}()
const DIAGNOSTIC_STATES_LOCK = Threads.SpinLock()

diagnostic_state(ctx::Context) =
    @lock DIAGNOSTIC_STATES_LOCK get(DIAGNOSTIC_STATES, ctx.ref, nothing)

function prepare_diagnostic(ctx::Context)
    state = diagnostic_state(ctx)
    state === nothing || (state.error = nothing)
    return nothing
end

"""
    LLVM.collect_warnings!(ctx::Context, warnings::Union{Nothing,Vector{String}})

Collect the warnings that LLVM reports in `ctx` in `warnings`, instead of logging them with
`@warn` as they are reported. Passing `nothing` restores logging. Returns the previous
setting, which is to be restored afterwards:

```julia
warnings = String[]
previous = LLVM.collect_warnings!(ctx, warnings)
try
    # ...
finally
    LLVM.collect_warnings!(ctx, previous)
end
```

This is for code that must not switch tasks, e.g., generated functions: logging may write
to a stream that yields, while the warnings are reported from a callback that LLVM calls.
Such code collects the warnings and reports them once it is allowed to, or using a logger
that does not yield.

Contexts that were not created by LLVM.jl have no diagnostic handler; for those this
function does nothing and returns `nothing`.

See also: [`LLVM.collect_warnings`](@ref)
"""
function collect_warnings!(ctx::Context, warnings::Union{Nothing,Vector{String}})
    state = diagnostic_state(ctx)
    state === nothing && return nothing
    previous = state.warnings
    state.warnings = warnings
    return previous
end

"""
    LLVM.collect_warnings(f, [ctx::Context]) -> (result, warnings)

Call `f()`, collecting the warnings that LLVM reports in `ctx` (by default, the active
context) instead of logging them. Returns the result of `f` and the warnings.

See also: [`LLVM.collect_warnings!`](@ref)
"""
function collect_warnings(f, ctx::Context=context())
    warnings = String[]
    previous = collect_warnings!(ctx, warnings)
    result = try
        f()
    finally
        collect_warnings!(ctx, previous)
    end
    return result, warnings
end

function check_diagnostic(ctx::Context, failed::Bool=false,
                          fallback::String="LLVM operation failed")
    state = diagnostic_state(ctx)
    if state !== nothing && state.error !== nothing
        msg = state.error
        state.error = nothing
        throw(LLVMException(msg))
    elseif failed
        throw(LLVMException(fallback))
    end
    return nothing
end

function yield_callback(ctx_ref::API.LLVMContextRef, args::Ptr{Cvoid})
    @assert args == C_NULL

    # TODO: is this allowed? can we yield out of an active `ccall`?
    yield()
end

function _install_handlers(ctx::Context)
    # set yield callback
    callback = @cfunction(yield_callback, Cvoid, (API.LLVMContextRef, Ptr{Cvoid}))
    # NOTE: disabled until proven safe
    #API.LLVMContextSetYieldCallback(ctx, callback, C_NULL)

    # set diagnostic callback
    state = DiagnosticState(ctx.library)
    @lock DIAGNOSTIC_STATES_LOCK DIAGNOSTIC_STATES[ctx.ref] = state
    handler = @cfunction(handle_diagnostic, Cvoid, (API.LLVMDiagnosticInfoRef, Ptr{Cvoid}))
    API.LLVMContextSetDiagnosticHandler(ctx, handler, Base.pointer_from_objref(state))

    return nothing
end

function _remove_handlers(ctx::Context)
    API.LLVMContextSetDiagnosticHandler(ctx, C_NULL, C_NULL)
    @lock DIAGNOSTIC_STATES_LOCK delete!(DIAGNOSTIC_STATES, ctx.ref)
    return nothing
end

function _install_handlers()
    # LLVM fatal handlers are notifications before unconditional exit/abort,
    # not recovery hooks. Keep LLVM's default reporting and termination path.
    return nothing
end
