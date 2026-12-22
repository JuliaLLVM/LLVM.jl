@vocabulary ORC LLJITBuilder, LLJIT, ExecutionSession, JITDylib, OrcTargetAddress
@vocabulary ORC TargetMachineBuilder, target_machine_builder!, linking_layer_creator!
@vocabulary ORC mangle, lookup, intern
@vocabulary ORC ObjectLinkingLayer, register!
@vocabulary ORC LLVMSymbol, retain, release, SymbolFlags, define!, absolute_symbols
@vocabulary ORC DefinitionGenerator, DynamicLibrarySearchGenerator
@vocabulary ORC CustomDefinitionGenerator, check_callback_error!
@vocabulary ORC lookup_dylib, ResourceTracker, transfer!
@vocabulary ORC link_order!, add_to_link_order!, remove_from_link_order!
@vocabulary ORC IRTransformLayer, IRCompileLayer, transform!
@vocabulary ORC MaterializationResponsibility, MaterializationUnit, CustomMaterializationUnit, emit!
@vocabulary ORC LocalIndirectStubsManager, LocalLazyCallThroughManager, lazy_reexports

include("executionengine/utils.jl")


## target machine builder

"""
    TargetMachineBuilder()
    TargetMachineBuilder(tm::TargetMachine)

Create a builder of target machines, as used by an [`LLJITBuilder`](@ref) to create the
target machines that compile code. The builder either targets the host, or is based on
`tm`, taking ownership of it.

The builder is consumed by [`target_machine_builder!`](@ref); otherwise, it needs to be
disposed of using `dispose` or the do-block form, which do nothing once it has been
consumed.
"""
mutable struct TargetMachineBuilder
    ref::API.LLVMOrcJITTargetMachineBuilderRef
    const library::Library
    owned::Bool

    function TargetMachineBuilder(ref::API.LLVMOrcJITTargetMachineBuilderRef;
                                  library::Library=LLVM.library())
        ref == C_NULL && throw(UndefRefError())
        mark_alloc(new(ref, library, true))
    end
end

argument_library(x::TargetMachineBuilder) = x.library
Base.unsafe_convert(::Type{API.LLVMOrcJITTargetMachineBuilderRef},
                    tmb::TargetMachineBuilder) = check_owned(tmb).ref

consume!(tmb::TargetMachineBuilder) = consume_owned!(tmb)


function TargetMachineBuilder()
    ref = Ref{API.LLVMOrcJITTargetMachineBuilderRef}()
    @check API.LLVMOrcJITTargetMachineBuilderDetectHost(ref)
    TargetMachineBuilder(ref[])
end

TargetMachineBuilder(tm::TargetMachine) =
    TargetMachineBuilder(
        API.LLVMOrcJITTargetMachineBuilderCreateFromTargetMachine(tm.library, consume!(tm));
        tm.library)

TargetMachineBuilder(f::Core.Function, args...) =
    with_disposal(f, TargetMachineBuilder(args...))

dispose(tmb::TargetMachineBuilder) =
    dispose_owned(API.LLVMOrcDisposeJITTargetMachineBuilder, tmb)

include("executionengine/lljit.jl")

"""
    ExecutionSession

The execution session of a JIT, which manages the JIT's JITDylibs and symbol string pool.
It is available as the `execution_session` property of a JIT.
"""
@checked struct ExecutionSession
    ref::API.LLVMOrcExecutionSessionRef
    library::Library
end
ExecutionSession(ref::API.LLVMOrcExecutionSessionRef) = ExecutionSession(ref, library())

argument_library(x::ExecutionSession) = x.library
Base.unsafe_convert(::Type{API.LLVMOrcExecutionSessionRef}, es::ExecutionSession) = es.ref

execution_session(lljit::LLJIT) =
    ExecutionSession(API.LLVMOrcLLJITGetExecutionSession(lljit), lljit.library)

@property LLJIT execution_session

"""
    ObjectLinkingLayer

An object linking layer, based on RuntimeDyld, for use with
[`linking_layer_creator!`](@ref). Use `register!` to attach a `JITEventListener` to it.

The layer is consumed by returning it from a linking layer creator, which hands it over to
the JIT; otherwise, it needs to be disposed of using `dispose` or the do-block form of the
constructor, which do nothing once it has been consumed.
"""
mutable struct ObjectLinkingLayer
    ref::API.LLVMOrcObjectLayerRef
    const library::Library
    owned::Bool

    function ObjectLinkingLayer(ref::API.LLVMOrcObjectLayerRef;
                                library::Library=LLVM.library())
        ref == C_NULL && throw(UndefRefError())
        mark_alloc(new(ref, library, true))
    end
end

argument_library(x::ObjectLinkingLayer) = x.library
Base.unsafe_convert(::Type{API.LLVMOrcObjectLayerRef}, oll::ObjectLinkingLayer) =
    check_owned(oll).ref

consume!(oll::ObjectLinkingLayer) = consume_owned!(oll)

"""
    ObjectLinkingLayer(es::ExecutionSession,
                       triple::AbstractString=LLVM.default_triple();
                       override_object_flags=nothing, auto_claim_object_symbols=nothing)

Create a RuntimeDyld-based object linking layer that allocates memory using a
`SectionMemoryManager`.

The layer is configured the same way LLJIT configures its default object layer for
`triple`, which should describe the object files the layer will link. Objects for COFF
targets (e.g., Windows) do not carry reliable symbol visibility information, so on those
targets the layer uses the symbol flags from the IR instead of from the object file
(`override_object_flags`), and takes responsibility for additional symbols that code
generation introduced (`auto_claim_object_symbols`). Pass `true` or `false` to either
keyword argument to override the default.

The triple defaults to the host's. In a [`linking_layer_creator!`](@ref) callback, pass the
triple the callback receives:

```julia
linking_layer_creator!(builder) do es, triple
    ObjectLinkingLayer(es, triple)
end
```

On LLVM 21 and newer, that is the triple of the process executing the code rather than
that of the target machine, so pass the target's triple explicitly when JIT-compiling for
a different object format.
"""
function ObjectLinkingLayer(es::ExecutionSession,
                            triple::AbstractString=LLVM.default_triple();
                            override_object_flags::Union{Nothing,Bool}=nothing,
                            auto_claim_object_symbols::Union{Nothing,Bool}=nothing)
    triple = Base.cconvert(Cstring, triple)
    Base.unsafe_convert(Cstring, triple)  # validate embedded NUL before allocating the layer
    lib = es.library
    ref = API.LLVMOrcCreateRTDyldObjectLinkingLayerWithSectionMemoryManager(es)
    try
        API.LLVMOrcRTDyldObjectLinkingLayerApplyTargetDefaults(lib, ref, triple)
        if override_object_flags !== nothing
            API.LLVMOrcRTDyldObjectLinkingLayerSetOverrideObjectFlagsWithResponsibilityFlags(
                lib, ref, override_object_flags)
        end
        if auto_claim_object_symbols !== nothing
            API.LLVMOrcRTDyldObjectLinkingLayerSetAutoClaimResponsibilityForObjectSymbols(
                lib, ref, auto_claim_object_symbols)
        end
    catch
        API.LLVMExtraDisposeRTDyldObjectLinkingLayer(lib, ref)
        rethrow()
    end
    ObjectLinkingLayer(ref; library=lib)
end

ObjectLinkingLayer(f::Core.Function, args...; kwargs...) =
    with_disposal(f, ObjectLinkingLayer(args...; kwargs...))

# LLVMOrcDisposeObjectLayer leaves the layer registered with its execution session (#629)
dispose(oll::ObjectLinkingLayer) =
    dispose_owned(API.LLVMExtraDisposeRTDyldObjectLinkingLayer, oll)

function register!(oll::ObjectLinkingLayer, listener::JITEventListener)
    API.LLVMOrcRTDyldObjectLinkingLayerRegisterJITEventListener(oll, listener)
end

mutable struct ObjectLinkingLayerCreator
    cb
    exception::Union{Nothing,Tuple{Any,Vector}}
    # the library of the JIT, as the callback may run on another thread
    library::Library
    # the world that the callback runs in: that of the caller of `LLJIT(builder)`, which
    # calls it (see `caller_world`)
    world::UInt
    ObjectLinkingLayerCreator(cb) = new(cb, nothing, library(), caller_world())
end

function ollc_callback(ctx::Ptr{Cvoid}, es::API.LLVMOrcExecutionSessionRef, triple::Ptr{Cchar})
    ollc = Base.unsafe_pointer_to_objref(ctx)::ObjectLinkingLayerCreator
    return library!(ollc.library) do
        try
            layer = invoke_callback(ollc.world, ollc.cb, ExecutionSession(es),
                                    Base.unsafe_string(triple))::ObjectLinkingLayer
            check_library(ollc.library, layer)
            return consume!(layer)  # the JIT takes ownership of the layer
        catch err
            _capture_callback_exception!(ollc, err)
            # The C callback has no error return. Give LLJIT a valid default layer
            # so construction can finish normally and the Julia wrapper can throw.
            return API.LLVMOrcCreateRTDyldObjectLinkingLayerWithSectionMemoryManager(es)
        end
    end
end

"""
    linking_layer_creator!(builder::LLJITBuilder, creator)

Install a Julia object-layer creator, called with the execution session and
target triple. The builder keeps it rooted until it is consumed by
[`LLJIT`](@ref). If it throws, the exception is rethrown as a
[`CallbackException`](@ref) after LLJIT construction returns through LLVM.
"""
function linking_layer_creator!(builder::LLJITBuilder, creator)
    linking_layer_creator!(builder, ObjectLinkingLayerCreator(creator))
end

function linking_layer_creator!(builder::LLJITBuilder, state::ObjectLinkingLayerCreator)
    state.exception = nothing
    state.library = builder.library
    push!(builder.roots, state)
    cb = @cfunction(ollc_callback,
                    API.LLVMOrcObjectLayerRef,
                    (Ptr{Cvoid}, API.LLVMOrcExecutionSessionRef, Ptr{Cchar}))
    linking_layer_creator!(builder, cb, Base.pointer_from_objref(state))
end

linking_layer_creator!(creator::Core.Function, builder::LLJITBuilder) =
    linking_layer_creator!(builder, creator)

include("executionengine/ts_module.jl")

"""
    LLVMSymbol

An interned symbol name: an entry in the symbol string pool of an [`ExecutionSession`](@ref).
ORC identifies symbols by their linker-mangled names, which [`mangle`](@ref) computes and
interns. Symbols from the same session are equal if and only if their names are.

Symbols are reference counted. Functions that return a symbol, like `mangle` and
[`intern`](@ref), return a new reference, which should eventually be released with
[`release`](@ref), or be passed to an API that takes ownership of it (e.g.,
[`absolute_symbols`](@ref)). Use [`retain`](@ref) to create an additional
reference, e.g., to pass a symbol to multiple such APIs, or when passing on a symbol that
was only borrowed.
"""
@checked struct LLVMSymbol
    ref::API.LLVMOrcSymbolStringPoolEntryRef
    library::Library
end
LLVMSymbol(ref::API.LLVMOrcSymbolStringPoolEntryRef) = LLVMSymbol(ref, library())

argument_library(x::LLVMSymbol) = x.library
Base.unsafe_convert(::Type{API.LLVMOrcSymbolStringPoolEntryRef}, sym::LLVMSymbol) = sym.ref
Base.convert(::Type{API.LLVMOrcSymbolStringPoolEntryRef}, sym::LLVMSymbol) = sym.ref

function Base.cconvert(::Type{Cstring}, sym::LLVMSymbol)
    return API.LLVMOrcSymbolStringPoolEntryStr(sym)
end

Base.String(sym::LLVMSymbol) = Base.unsafe_string(API.LLVMOrcSymbolStringPoolEntryStr(sym))
Base.string(sym::LLVMSymbol) = String(sym)

function Base.show(io::IO, sym::LLVMSymbol)
    show(io, typeof(sym))
    print(io, "(")
    show(io, String(sym))
    print(io, ")")
end

"""
    intern(es::ExecutionSession, name) -> LLVMSymbol

Intern `name`, as is, in the symbol string pool of `es`. The caller owns the returned
reference; see [`LLVMSymbol`](@ref).
"""
function intern(es::ExecutionSession, string)
    entry = API.LLVMOrcExecutionSessionIntern(es, string)
    LLVMSymbol(entry, es.library)
end

"""
    release(sym::LLVMSymbol)

Release a reference to the symbol `sym`.
"""
function release(sym::LLVMSymbol)
    API.LLVMOrcReleaseSymbolStringPoolEntry(sym)
end

"""
    retain(sym::LLVMSymbol)

Acquire an additional reference to the symbol `sym`.
"""
function retain(sym::LLVMSymbol)
    API.LLVMOrcRetainSymbolStringPoolEntry(sym)
end

# ORC always uses linker-mangled symbols internally (including for lookups, responsibility object maps, etc).
# IR uses non-linker-mangled names.
# If you're synthesizing IR from a requested-symbols map you'll need to demangle the name.
# Unfortunately we don't have a generic utility for that yet, but on MacOS it just means
# dropping the leading '_' if there is one, or prepending a \01 prefix (see https://llvm.org/docs/LangRef.html#identifiers)

"""
    mangle(jit, name) -> LLVMSymbol

Apply the target's linker mangling to `name` (e.g., prefixing an underscore on macOS), and
intern the result in the JIT's execution session. The caller owns the returned reference;
see [`LLVMSymbol`](@ref).
"""
function mangle(lljit::LLJIT, name)
    entry = API.LLVMOrcLLJITMangleAndIntern(lljit, name)
    return LLVMSymbol(entry, lljit.library)
end


## symbol flags

"""
    SymbolFlags(; exported=true, callable=false, weak=false,
                materialization_side_effects_only=false, target_flags=0)

The flags of a JIT symbol definition, as used by [`absolute_symbols`](@ref),
[`CustomMaterializationUnit`](@ref) and [`lazy_reexports`](@ref): whether the symbol is
`exported` from its JITDylib, whether it is `callable` (a function), whether it is `weak`
(and can be overridden by another definition), and whether it only stands for the side
effects of materializing it, without an address. `target_flags` are specific to the target
(e.g., whether an ARM function uses the Thumb instruction set), and must fit in a byte.
"""
struct SymbolFlags
    exported::Bool
    callable::Bool
    weak::Bool
    materialization_side_effects_only::Bool
    target_flags::UInt8
end

function SymbolFlags(; exported::Bool=true, callable::Bool=false, weak::Bool=false,
                     materialization_side_effects_only::Bool=false,
                     target_flags::Integer=0)
    0 <= target_flags <= typemax(UInt8) ||
        throw(ArgumentError("target_flags must be between 0 and 255, got $target_flags"))
    SymbolFlags(exported, callable, weak, materialization_side_effects_only,
                UInt8(target_flags))
end

function Base.show(io::IO, flags::SymbolFlags)
    default = SymbolFlags()
    kwargs = String[]
    for field in fieldnames(SymbolFlags)
        val = getfield(flags, field)
        val == getfield(default, field) && continue
        push!(kwargs, "$field=$(val isa Bool ? val : Int(val))")
    end
    print(io, "SymbolFlags(", join(kwargs, ", "), ")")
end

function Base.convert(::Type{API.LLVMJITSymbolFlags}, flags::SymbolFlags)
    generic = UInt8(0)
    flags.exported && (generic |= UInt8(API.LLVMJITSymbolGenericFlagsExported))
    flags.weak && (generic |= UInt8(API.LLVMJITSymbolGenericFlagsWeak))
    flags.callable && (generic |= UInt8(API.LLVMJITSymbolGenericFlagsCallable))
    flags.materialization_side_effects_only &&
        (generic |= UInt8(API.LLVMJITSymbolGenericFlagsMaterializationSideEffectsOnly))
    return API.LLVMJITSymbolFlags(generic, flags.target_flags)
end

check_symbol_flags(flags::SymbolFlags) = flags
check_symbol_flags(flags) =
    throw(ArgumentError("symbol flags must be SymbolFlags, got a $(typeof(flags))"))

# check the names of a symbol map before any of them is handed over to LLVM
# check symbol names, returning the library they belong to (by default, the current one)
function check_symbol_names(names, what="symbol")
    for name in names
        name isa LLVMSymbol ||
            throw(ArgumentError("$what names must be LLVMSymbols, got a $(typeof(name))"))
    end
    allunique(names) || throw(ArgumentError("duplicate $what names"))
    lib = isempty(names) ? library() : first(names).library
    for name in names
        check_library(lib, name)
    end
    return lib
end

"""
    LLVM.JITDylib

A JIT dynamic library: a set of symbol definitions in an execution session, which can be
looked up and linked against.

# Properties

    jd.default_resource_tracker

The resource tracker that tracks code added to the JITDylib without an explicit tracker.
The tracker is owned by the JITDylib, so disposing of it is not required (and does
nothing). Removing the tracker, or clearing the JITDylib, destroys it, so get it again
afterwards.
"""
@checked struct JITDylib
    ref::API.LLVMOrcJITDylibRef
    library::Library
end
JITDylib(ref::API.LLVMOrcJITDylibRef) = JITDylib(ref, library())

argument_library(x::JITDylib) = x.library
@properties JITDylib

Base.unsafe_convert(::Type{API.LLVMOrcJITDylibRef}, jd::JITDylib) = jd.ref

main_dylib(lljit::LLJIT) =
    JITDylib(API.LLVMOrcLLJITGetMainJITDylib(lljit), lljit.library)

@property LLJIT main_dylib


"""
    JITDylib(es::ExecutionSession, name; bare=false)

Adds a new JITDylib to the ExecutionSession. The name must be unique and
the `bare=true` no standard platform symbols are made available.
"""
function JITDylib(es::ExecutionSession, name; bare=false)
    if bare
        ref = API.LLVMOrcExecutionSessionCreateBareJITDylib(es, name)
    else
        ref = Ref{API.LLVMOrcJITDylibRef}()
        @check es.library API.LLVMOrcExecutionSessionCreateJITDylib(es, ref, name)
        ref = ref[]
    end
    JITDylib(ref, es.library)
end
Base.string(jd::JITDylib) =
    unsafe_message(jd.library, API.LLVMDumpJitDylibToString(jd))

function Base.show(io::IO, ::MIME"text/plain", jd::JITDylib)
    output = string(jd)
    print(io, output)
end

## definition generators

"""
    DefinitionGenerator

A generator that ORC consults when a lookup fails to find a symbol in a
[`JITDylib`](@ref), giving it the opportunity to define that symbol.

Attach a generator to a JITDylib with [`add!`](@ref add!(::JITDylib, ::DefinitionGenerator)),
which transfers ownership to the JITDylib. A generator that is never added should be
disposed of with [`dispose`](@ref dispose(::DefinitionGenerator)).

See also: [`DynamicLibrarySearchGenerator`](@ref), [`CustomDefinitionGenerator`](@ref).
"""
mutable struct DefinitionGenerator
    ref::API.LLVMOrcDefinitionGeneratorRef
    const library::Library
    owned::Bool

    function DefinitionGenerator(ref::API.LLVMOrcDefinitionGeneratorRef;
                                 library::Library=LLVM.library())
        ref == C_NULL && throw(UndefRefError())
        mark_alloc(new(ref, library, true))
    end
end

argument_library(x::DefinitionGenerator) = x.library
Base.unsafe_convert(::Type{API.LLVMOrcDefinitionGeneratorRef}, dg::DefinitionGenerator) =
    check_owned(dg).ref

consume!(dg::DefinitionGenerator) = consume_owned!(dg)

"""
    dispose(dg::DefinitionGenerator)

Dispose of a definition generator, unless it was added to a JITDylib (which owns it then).
"""
dispose(dg::DefinitionGenerator) = dispose_owned(API.LLVMOrcDisposeDefinitionGenerator, dg)

"""
    add!(jd::JITDylib, dg::DefinitionGenerator)

Attach the definition generator `dg` to `jd`. The JITDylib takes ownership of the
generator, so `dg` can't be added again, and disposing of it does nothing.
"""
function add!(jd::JITDylib, dg::DefinitionGenerator)
    check_library(jd.library, dg)
    API.LLVMOrcJITDylibAddGenerator(jd, consume!(dg))
    return
end

"""
    DynamicLibrarySearchGenerator(jit)
    DynamicLibrarySearchGenerator(jit, path::AbstractString)

Create a [`DefinitionGenerator`](@ref) that resolves symbols by looking them up in the
current process, or in the dynamic library at `path`. That library is loaded when creating
the generator, and stays loaded for the remainder of the process.

The generator is specific to the target of `jit`, whose linker mangling it undoes before
looking up symbols. The do-block form disposes of the generator afterwards, unless it was
added to a JITDylib.
"""
DynamicLibrarySearchGenerator(jit::Union{LLJIT,JuliaOJIT}) =
    library!(() -> process_search_generator(global_prefix(jit)), argument_library(jit))

DynamicLibrarySearchGenerator(jit::Union{LLJIT,JuliaOJIT}, path::AbstractString) =
    library!(() -> library_search_generator(path, global_prefix(jit)),
             argument_library(jit))

DynamicLibrarySearchGenerator(f::Core.Function, args...) =
    with_disposal(f, DynamicLibrarySearchGenerator(args...))

function process_search_generator(prefix)
    ref = Ref{API.LLVMOrcDefinitionGeneratorRef}()
    @check API.LLVMOrcCreateDynamicLibrarySearchGeneratorForProcess(ref, prefix, C_NULL,
                                                                    C_NULL)
    DefinitionGenerator(ref[])
end

function library_search_generator(path, prefix)
    ref = Ref{API.LLVMOrcDefinitionGeneratorRef}()
    @check API.LLVMOrcCreateDynamicLibrarySearchGeneratorForPath(ref, path, prefix, C_NULL,
                                                                 C_NULL)
    DefinitionGenerator(ref[])
end

function __try_to_generate(generator::API.LLVMOrcDefinitionGeneratorRef, ctx::Ptr{Cvoid},
                           lookup_state::Ptr{API.LLVMOrcLookupStateRef},
                           kind::API.LLVMOrcLookupKind, jd::API.LLVMOrcJITDylibRef,
                           jd_flags::API.LLVMOrcJITDylibLookupFlags,
                           lookup_set::API.LLVMOrcCLookupSet, lookup_set_size::Csize_t)
    dg = Base.unsafe_pointer_to_objref(ctx)::CustomDefinitionGenerator
    return library!(dg.dg.library) do
        try
            elements = Base.unsafe_wrap(Array, lookup_set, lookup_set_size)
            symbols = [LLVMSymbol(el.Name) => el.LookupFlags for el in elements]
            dg.callback(kind, JITDylib(jd), jd_flags, symbols)
            return API.LLVMErrorRef(C_NULL)
        catch err
            # Julia exceptions cannot unwind through LLVM, so report the failure to ORC
            # and keep the exception around for check_callback_error!.
            _capture_callback_exception!(dg, err)
            msg = try
                sprint(showerror, err)
            catch
                "unprintable $(typeof(err))"
            end
            return API.LLVMCreateStringError("exception in ORC definition generator: $msg")
        end
    end
end

function __dispose_generator(ctx::Ptr{Cvoid})
    dg = Base.unsafe_pointer_to_objref(ctx)::CustomDefinitionGenerator
    @lock CUSTOM_DG_LOCK delete!(CUSTOM_DG_ROOTS, dg)
    return
end

"""
    CustomDefinitionGenerator(f)

Create a definition generator that calls `f(kind, jd, jd_flags, lookup_set)` whenever a
lookup fails to find symbols in the JITDylib the generator is attached to. The arguments
mirror those of LLVM's `DefinitionGenerator::tryToGenerate`:

- `kind::LLVM.LookupKind.T`: whether this is a static (linker) lookup, or a
  `dlsym`-like one;
- `jd::JITDylib`: the JITDylib to define the symbols in;
- `jd_flags::LLVM.JITDylibLookupFlags.T`: whether the lookup matches only exported
  symbols, or all of them;
- `lookup_set::Vector{Pair{LLVMSymbol,LLVM.SymbolLookupFlags.T}}`: the
  linker-mangled names of the symbols that were not found, each paired with a flag
  indicating whether the symbol is required or only weakly referenced.

`f` should define the symbols it can provide in `jd`, e.g., using [`define!`](@ref).
Symbols it does not define are left to other generators and JITDylibs in the search order,
and its return value is ignored.
The names in `lookup_set` are only valid during the call; retain them with `retain`
before handing them to functions that take ownership, like `absolute_symbols`.

If `f` throws, the lookup fails with an LLVM error that includes the exception message. The
original exception can be retrieved by calling `check_callback_error!` on the generator,
which rethrows it as a [`CallbackException`](@ref).

`f` runs synchronously on the thread performing the lookup, while LLVM holds locks that
serialize definition generation. It must not perform lookups that can reach the same
JITDylib again, as that may deadlock. Asynchronous generation (suspending the lookup) is
not supported.

The generator is used like a [`DefinitionGenerator`](@ref): attach it to a JITDylib
with `add!`, which keeps it alive for the lifetime of that JITDylib, or `dispose` it. Its
callback stays rooted until LLVM destroys the generator.
"""
mutable struct CustomDefinitionGenerator
    callback
    exception::Union{Nothing,Tuple{Any,Vector}}
    dg::DefinitionGenerator

    function CustomDefinitionGenerator(callback)
        this = new(callback, nothing)

        # LLVM only holds a raw pointer to the generator, so root it until LLVM disposes
        # of it (either when its JITDylib is destroyed, or when we dispose of it manually).
        @lock CUSTOM_DG_LOCK push!(CUSTOM_DG_ROOTS, this)

        ref = API.LLVMOrcCreateCustomCAPIDefinitionGenerator(
            @cfunction(__try_to_generate, API.LLVMErrorRef,
                       (API.LLVMOrcDefinitionGeneratorRef, Ptr{Cvoid},
                        Ptr{API.LLVMOrcLookupStateRef}, API.LLVMOrcLookupKind,
                        API.LLVMOrcJITDylibRef, API.LLVMOrcJITDylibLookupFlags,
                        API.LLVMOrcCLookupSet, Csize_t)),
            Base.pointer_from_objref(this),
            @cfunction(__dispose_generator, Cvoid, (Ptr{Cvoid},)))
        this.dg = DefinitionGenerator(ref)
        return this
    end
end

const CUSTOM_DG_ROOTS = Base.IdSet{CustomDefinitionGenerator}()
const CUSTOM_DG_LOCK = ReentrantLock()

add!(jd::JITDylib, dg::CustomDefinitionGenerator) = add!(jd, dg.dg)
dispose(dg::CustomDefinitionGenerator) = dispose(dg.dg)

"""
    check_callback_error!(obj)

Rethrow the first exception that was captured from a Julia callback of `obj` (e.g., a
[`CustomDefinitionGenerator`](@ref) or [`CustomMaterializationUnit`](@ref)) as a
[`CallbackException`](@ref), clearing it. Returns `nothing` if no exception was captured.

Exceptions cannot propagate through LLVM, so callbacks that throw are reported to LLVM as
failures instead, typically resulting in a generic error from the operation that triggered
the callback.
"""
function check_callback_error! end

function check_callback_error!(dg::CustomDefinitionGenerator)
    exception = _take_callback_exception!(dg)
    exception === nothing && return nothing
    err, bt = exception
    throw(CallbackException("ORC definition generator", err, bt))
end


"""
    lookup_dylib(es::ExecutionSession, name) -> Union{JITDylib,Nothing}

Get the JITDylib called `name` in `es`, or `nothing` if there is none.
"""
function lookup_dylib(es::ExecutionSession, name)
    ref = API.LLVMOrcExecutionSessionGetJITDylibByName(es, name)
    if ref == C_NULL
        return
    end
    JITDylib(ref, es.library)
end

"""
    add!(lljit::LLJIT, jd::JITDylib, obj::MemoryBuffer)
    add!(lljit::LLJIT, jd::JITDylib, tsm::ThreadSafeModule)
    add!(lljit::LLJIT, rt::ResourceTracker, obj_or_tsm)

Add an object file or IR module to `jd`, or to the JITDylib of the resource tracker `rt`.
The code is compiled and linked lazily, when one of its symbols is looked up. The object
or module is consumed, even if adding it fails.
"""
function add!(lljit::LLJIT, jd::JITDylib, obj::MemoryBuffer)
    check_library(lljit.library, jd, obj)
    # consumed, even on failure
    err = API.LLVMOrcLLJITAddObjectFile(lljit, jd, consume!(obj))
    @check lljit.library err
    return
end

# LLVMOrcLLJITAddObjectFileWithRT(J, RT, ObjBuffer)

function add!(lljit::LLJIT, jd::JITDylib, mod::ThreadSafeModule)
    check_library(lljit.library, jd, mod)
    # consumed, even on failure
    check_has_module(mod)
    err = API.LLVMOrcLLJITAddLLVMIRModule(lljit, jd, consume!(mod))
    @check lljit.library err
    return
end

# LLVMOrcLLJITAddLLVMIRModuleWithRT(J, JD, TSM)

"""
    empty!(jd::JITDylib)

Remove all code and data from `jd`, releasing the resources of all of its resource
trackers.
"""
function Base.empty!(jd::JITDylib)
    @check jd.library API.LLVMOrcJITDylibClear(jd)
    return jd
end


## link order

lookup_flags(exported_only::Bool) =
    exported_only ? API.LLVMOrcJITDylibLookupFlagsMatchExportedSymbolsOnly :
                    API.LLVMOrcJITDylibLookupFlagsMatchAllSymbols

"""
    add_to_link_order!(jd::JITDylib, other::JITDylib; exported_only=true)

Append `other` to the link order of `jd`. The link order is the list of JITDylibs in which
ORC resolves the symbols that the code in `jd` refers to. ORC searches the list from the
first entry to the last entry.

With `exported_only=true`, the code in `jd` can only use the exported symbols of `other`.
With `exported_only=false`, it can use all symbols of `other`.

Both JITDylibs must belong to the same execution session: the JITDylibs of Julia's JIT can
only be linked to each other, and not to those of an [`LLJIT`](@ref). `other` is added even
if the link order already contains it.

See also: [`remove_from_link_order!`](@ref), [`link_order!`](@ref).
"""
function add_to_link_order!(jd::JITDylib, other::JITDylib; exported_only::Bool=true)
    check_library(jd.library, other)
    @check jd.library API.LLVMExtraJITDylibAddToLinkOrder(jd, other,
                                                          lookup_flags(exported_only))
    return jd
end

"""
    remove_from_link_order!(jd::JITDylib, other::JITDylib)

Remove the first occurrence of `other` from the link order of `jd`. This does nothing if the
link order does not contain `other`.

See also: [`add_to_link_order!`](@ref), [`link_order!`](@ref).
"""
function remove_from_link_order!(jd::JITDylib, other::JITDylib)
    check_library(jd.library, other)
    API.LLVMExtraJITDylibRemoveFromLinkOrder(jd, other)
    return jd
end

"""
    link_order!(jd::JITDylib, others; exported_only=true, self_first=true)

Replace the link order of `jd` with the JITDylibs in `others`, in that sequence.
`exported_only` applies to each entry: see [`add_to_link_order!`](@ref).

With `self_first=true`, ORC puts `jd` at the start of the link order, and matches all
symbols of `jd`. Thus the code in `jd` continues to see the other symbols in `jd`. If
`others` starts with `jd`, ORC does not add `jd` again, and that entry keeps the lookup
flags given by `exported_only`.

!!! warning
    The link order of a JITDylib that Julia's JIT creates contains the internal JITDylibs
    that provide Julia's symbols. Replacing it drops them, so code in the JITDylib that ORC
    links afterwards can no longer use Julia's symbols. Use [`add_to_link_order!`](@ref) to
    extend the link order instead.

See also: [`add_to_link_order!`](@ref), [`remove_from_link_order!`](@ref).
"""
function link_order!(jd::JITDylib, others; exported_only::Bool=true,
                     self_first::Bool=true)
    flags = lookup_flags(exported_only)
    order = API.LLVMOrcCJITDylibSearchOrderElement[]
    for other in others
        other isa JITDylib ||
            throw(ArgumentError(
                "link order entries must be JITDylibs, got a $(typeof(other))"))
        check_library(jd.library, other)
        push!(order, API.LLVMOrcCJITDylibSearchOrderElement(other.ref, flags))
    end
    @check jd.library API.LLVMExtraJITDylibSetLinkOrder(jd, order, length(order), self_first)
    return jd
end


## resource trackers

"""
    ResourceTracker(jd::JITDylib)
    ResourceTracker(f, jd::JITDylib)

Create a resource tracker for `jd`. Code added using a tracker, with
`add!(jit, rt, tsm_or_object)`, can later be removed from the JIT using
[`remove!`](@ref remove!(::ResourceTracker)), without affecting other code in `jd`.

Resource trackers are reference counted: the returned reference needs to be released using
[`dispose`](@ref dispose(::ResourceTracker)), or by using the do-block form. Releasing a
tracker does not remove the code it tracks; that code then remains in `jd` until `jd` is
cleared.

See also: the [`default_resource_tracker`](@ref LLVM.JITDylib) property of a
JITDylib.
"""
mutable struct ResourceTracker
    # mutable, so that the memory checker can tell multiple references apart
    ref::API.LLVMOrcResourceTrackerRef
    const library::Library
    owned::Bool     # whether we hold a reference that needs to be released
    borrowed::Bool  # whether the tracker is borrowed from its JITDylib (the default one)

    function ResourceTracker(ref::API.LLVMOrcResourceTrackerRef; borrowed::Bool=false,
                             library::Library=LLVM.library())
        ref == C_NULL && throw(UndefRefError())
        new(ref, library, !borrowed, borrowed)
    end
end

argument_library(rt::ResourceTracker) = rt.library

function check_usable(rt::ResourceTracker)
    rt.owned || rt.borrowed ||
        throw(ArgumentError("This ResourceTracker has been disposed of"))
    return mark_use(rt)
end

Base.unsafe_convert(::Type{API.LLVMOrcResourceTrackerRef}, rt::ResourceTracker) =
    check_usable(rt).ref

function ResourceTracker(jd::JITDylib)
    mark_alloc(ResourceTracker(API.LLVMOrcJITDylibCreateResourceTracker(jd);
                               library=jd.library))
end

ResourceTracker(f::Core.Function, jd::JITDylib) =
    with_disposal(f, ResourceTracker(jd))

function default_resource_tracker(jd::JITDylib)
    # contrary to its documentation, LLVMOrcJITDylibGetDefaultResourceTracker does not
    # retain the tracker, so we should not release it either.
    # See https://github.com/llvm/llvm-project/issues/227221
    ResourceTracker(API.LLVMOrcJITDylibGetDefaultResourceTracker(jd); borrowed=true,
                    library=jd.library)
end

@property JITDylib default_resource_tracker

"""
    dispose(rt::ResourceTracker)

Release a reference to the resource tracker `rt`, after which it can't be used anymore.
This does not remove the tracked code. Disposing of a tracker again, or of the default
tracker of a JITDylib, does nothing.
"""
dispose(rt::ResourceTracker) = dispose_owned(API.LLVMOrcReleaseResourceTracker, rt)

"""
    remove!(rt::ResourceTracker)

Remove all code and data tracked by `rt` from the JIT. The tracker becomes defunct, and
cannot be used to add code anymore (but still needs to be disposed of). Removing the
default tracker of a JITDylib destroys it, so it can't be used anymore; the JITDylib then
creates a new default tracker when needed.

It is the caller's responsibility to ensure that the removed code is not executing, and
that no pointers into it are used anymore.
"""
function remove!(rt::ResourceTracker)
    err = API.LLVMOrcResourceTrackerRemove(rt)
    # the JITDylib releases its default tracker when removing it (even if that fails)
    rt.borrowed = false
    @check rt.library err
    return
end

"""
    transfer!(dst::ResourceTracker, src::ResourceTracker)

Transfer tracking of all resources from `src` to `dst`, which should belong to the same
JITDylib.
"""
function transfer!(dst::ResourceTracker, src::ResourceTracker)
    API.LLVMOrcResourceTrackerTransferTo(src, dst)
    return
end

function add!(lljit::LLJIT, rt::ResourceTracker, obj::MemoryBuffer)
    check_usable(rt)
    check_library(lljit.library, rt, obj)
    # consumed, even on failure
    err = API.LLVMOrcLLJITAddObjectFileWithRT(lljit, rt, consume!(obj))
    @check lljit.library err
    return
end

function add!(lljit::LLJIT, rt::ResourceTracker, mod::ThreadSafeModule)
    check_usable(rt)
    check_library(lljit.library, rt, mod)
    # consumed, even on failure
    check_has_module(mod)
    err = API.LLVMOrcLLJITAddLLVMIRModuleWithRT(lljit, rt, consume!(mod))
    @check lljit.library err
    return
end


## lookup

"""
    OrcTargetAddress

An address in the process that executes JIT-compiled code, as returned by
[`lookup`](@ref lookup(::LLJIT, ::Any)). Use `pointer` to convert it to a pointer.
"""
struct OrcTargetAddress
    ptr::API.LLVMOrcJITTargetAddress
end
Base.convert(::Type{API.LLVMOrcJITTargetAddress}, addr::OrcTargetAddress) = addr.ptr

Base.pointer(addr::OrcTargetAddress) = reinterpret(Ptr{Cvoid}, addr.ptr % UInt) # LLVMOrcTargetAddress is UInt64 even on 32-bit

OrcTargetAddress(ptr::Ptr{Cvoid}) = OrcTargetAddress(reinterpret(UInt, ptr))

"""
    lookup(lljit::LLJIT, [jd::JITDylib], name) -> OrcTargetAddress

Look up the symbol with (unmangled) name `name` in `jd`, defaulting to the main JITDylib,
materializing it if necessary. Throws an [`LLVMException`](@ref) if the symbol cannot be
found or materialized. Use `pointer` to convert the resulting address to a pointer.
"""
function lookup(lljit::LLJIT, name)
    result = Ref{API.LLVMOrcJITTargetAddress}()
    @check lljit.library API.LLVMOrcLLJITLookup(lljit, result, name)
    OrcTargetAddress(result[])
end

# state of an asynchronous execution session lookup
mutable struct SessionLookup
    done::Base.Event
    completed::Threads.Atomic{Bool}
    error::API.LLVMErrorRef
    address::API.LLVMOrcJITTargetAddress
    SessionLookup() = new(Base.Event(), Threads.Atomic{Bool}(false), C_NULL, 0)
end

# LLVM only holds a raw pointer to the lookup state, so root it until the lookup completes
const SESSION_LOOKUP_ROOTS = Base.IdSet{SessionLookup}()
const SESSION_LOOKUP_LOCK = ReentrantLock()

function __lookup_result(err::API.LLVMErrorRef, result::API.LLVMOrcCSymbolMapPairs,
                         num_pairs::Csize_t, ctx::Ptr{Cvoid})
    state = Base.unsafe_pointer_to_objref(ctx)::SessionLookup
    state.error = err
    if err == C_NULL
        # we only look up a single symbol
        state.address = unsafe_load(result).Sym.Address
    end
    # may be invoked from another thread, when materialization completes asynchronously
    state.completed[] = true
    notify(state.done)
    return
end

function lookup(lljit::LLJIT, jd::JITDylib, name)
    check_library(lljit.library, jd)
    es = execution_session(lljit)
    order = Ref(API.LLVMOrcCJITDylibSearchOrderElement(
        jd.ref, API.LLVMOrcJITDylibLookupFlagsMatchAllSymbols))
    symbols = Ref(API.LLVMOrcCLookupSetElement(
        mangle(lljit, name), API.LLVMOrcSymbolLookupFlagsRequiredSymbol))

    # like LLJIT::lookup, but with the JITDylib as search order
    state = SessionLookup()
    @lock SESSION_LOOKUP_LOCK push!(SESSION_LOOKUP_ROOTS, state)
    try
        API.LLVMOrcExecutionSessionLookup(es, API.LLVMOrcLookupKindStatic, order, 1,
                                          symbols, 1,
                                          @cfunction(__lookup_result, Cvoid,
                                                     (API.LLVMErrorRef,
                                                      API.LLVMOrcCSymbolMapPairs,
                                                      Csize_t, Ptr{Cvoid})),
                                          Base.pointer_from_objref(state))
        wait(state.done)
    finally
        # only unroot once LLVM is done with the state; if waiting was interrupted,
        # leak it instead.
        if state.completed[]
            @lock SESSION_LOOKUP_LOCK delete!(SESSION_LOOKUP_ROOTS, state)
        end
    end
    @check lljit.library state.error
    OrcTargetAddress(state.address)
end

"""
    IRTransformLayer

The layer of an [`LLJIT`](@ref) that transforms IR modules before they are compiled,
available as its `ir_transform_layer` property.
"""
@checked struct IRTransformLayer
    ref::API.LLVMOrcIRTransformLayerRef
    jit::LLJIT
end
Base.unsafe_convert(::Type{API.LLVMOrcIRTransformLayerRef}, il::IRTransformLayer) = il.ref

argument_library(il::IRTransformLayer) = il.jit.library

ir_transform_layer(lljit::LLJIT) =
    IRTransformLayer(API.LLVMOrcLLJITGetIRTransformLayer(lljit), lljit)

@property LLJIT ir_transform_layer

mutable struct IRTransform
    callback
    exception::Union{Nothing,Tuple{Any,Vector}}
    # the library of the JIT, as the transformation may run on another thread
    library::Library
    IRTransform(callback, library) = new(callback, nothing, library)
end

function __ir_transform(ctx::Ptr{Cvoid}, tsm_ref::Ptr{API.LLVMOrcThreadSafeModuleRef},
                        mr::API.LLVMOrcMaterializationResponsibilityRef)
    state = Base.unsafe_pointer_to_objref(ctx)::IRTransform
    return library!(state.library) do
        tsm = ThreadSafeModule(unsafe_load(tsm_ref); borrowed=true)
        responsibility = MaterializationResponsibility(mr; borrowed=true)
        try
            state.callback(tsm, responsibility)
            return API.LLVMErrorRef(C_NULL)
        catch err
            _capture_callback_exception!(state, err)
            # on failure, LLVM expects us to have disposed of the module
            API.LLVMOrcDisposeThreadSafeModule(unsafe_load(tsm_ref))
            unsafe_store!(tsm_ref, C_NULL)
            msg = try
                sprint(showerror, err)
            catch
                "unprintable $(typeof(err))"
            end
            return API.LLVMCreateStringError("exception in ORC IR transform: $msg")
        finally
            # both are only borrowed for the duration of the transformation
            tsm.borrowed = false
            responsibility.borrowed = false
        end
    end
end

"""
    transform!(f, layer::IRTransformLayer)

Install `f(tsm::ThreadSafeModule, mr::MaterializationResponsibility)` as the
transformation that `layer` applies to IR modules before they are compiled, replacing any
previous one. `f` should modify the module in place, e.g., by running an optimization
pipeline on it:

```julia
transform!(lljit.ir_transform_layer) do tsm, mr
    tsm() do mod
        run!("default<O2>", mod)
    end
end
```

Both arguments are borrowed: `f` should not dispose of them, or pass them to APIs that take
ownership. The Julia `LLJIT` wrapper used to install the transformation roots it. Keep that
exact wrapper alive until the native JIT is destroyed, especially when wrapping a foreign
JIT. Install the transformation before adding code. It may be called on whichever thread
materializes code.

If `f` throws, materialization of the module fails, and the original exception can be
retrieved by calling [`check_callback_error!`](@ref) on the layer.
"""
function transform!(f, il::IRTransformLayer)
    state = IRTransform(f, il.jit.library)
    # LLVM only holds a raw pointer to the transformation. Earlier transformations may
    # still be in use, so keep all of them alive until the JIT is disposed of.
    push!(il.jit.roots, state)
    API.LLVMOrcIRTransformLayerSetTransform(il,
        @cfunction(__ir_transform, API.LLVMErrorRef,
                   (Ptr{Cvoid}, Ptr{API.LLVMOrcThreadSafeModuleRef},
                    API.LLVMOrcMaterializationResponsibilityRef)),
        Base.pointer_from_objref(state))
    return
end

function check_callback_error!(il::IRTransformLayer)
    for state in il.jit.roots
        state isa IRTransform || continue
        exception = _take_callback_exception!(state)
        if exception !== nothing
            err, bt = exception
            throw(CallbackException("ORC IR transform", err, bt))
        end
    end
    return nothing
end


"""
    MaterializationResponsibility

The responsibility for materializing a set of symbols, as passed to the callback of a
[`CustomMaterializationUnit`](@ref). It is fulfilled by emitting code that defines
these symbols, e.g., using [`emit!`](@ref).

# Properties

    mr.requested_symbols

The names of the symbols that were requested from the materialization unit that `mr` is
responsible for, as a read-only view. The names are only fetched while iterating the view,
so use `collect` to get a vector.

These names are borrowed: retain them before handing them to APIs that take ownership, or
using them after the responsibility has been fulfilled.

# Ownership

A responsibility is consumed by [`emit!`](@ref), after which it can't be used anymore. The
responsibility that an IR transformation receives is borrowed: it can be used during the
transformation, but not be consumed.
"""
mutable struct MaterializationResponsibility
    ref::API.LLVMOrcMaterializationResponsibilityRef
    const library::Library
    owned::Bool     # whether we own the responsibility, i.e., it wasn't consumed or borrowed
    borrowed::Bool  # whether it is borrowed from LLVM (e.g., in an IR transform)

    function MaterializationResponsibility(ref::API.LLVMOrcMaterializationResponsibilityRef;
                                           borrowed::Bool=false,
                                           library::Library=LLVM.library())
        ref == C_NULL && throw(UndefRefError())
        new(ref, library, !borrowed, borrowed)
    end
end
@properties MaterializationResponsibility

argument_library(mr::MaterializationResponsibility) = mr.library

function check_usable(mr::MaterializationResponsibility)
    mr.owned || mr.borrowed ||
        throw(ArgumentError("This MaterializationResponsibility has been consumed"))
    return mr
end

Base.unsafe_convert(::Type{API.LLVMOrcMaterializationResponsibilityRef},
                    mr::MaterializationResponsibility) = check_usable(mr).ref

function check_consumable(mr::MaterializationResponsibility)
    mr.borrowed &&
        throw(ArgumentError("A borrowed MaterializationResponsibility can't be consumed"))
    return check_usable(mr)
end

function consume!(mr::MaterializationResponsibility)
    check_consumable(mr)
    mr.owned = false
    return mr.ref
end

"""
    emit!(layer, mr::MaterializationResponsibility, tsm::ThreadSafeModule)

Emit the IR module `tsm` through `layer` (an [`IRTransformLayer`](@ref) or
`IRCompileLayer`) to fulfill the responsibility `mr`. Both `mr` and `tsm` are
consumed; a responsibility that is borrowed, e.g., by an IR transformation, cannot be
emitted.
"""
function emit!(il::IRTransformLayer, mr::MaterializationResponsibility, tsm::ThreadSafeModule)
    check_consumable(mr)
    check_consumable(tsm)
    check_library(il.jit.library, mr, tsm)
    API.LLVMOrcIRTransformLayerEmit(il, consume!(mr), consume!(tsm))
end


struct MaterializationResponsibilityRequestedSymbolSet
    mr::MaterializationResponsibility
end

requested_symbols(mr::MaterializationResponsibility) =
    MaterializationResponsibilityRequestedSymbolSet(mr)

@property MaterializationResponsibility requested_symbols

function collect_requested_symbols(mr::MaterializationResponsibility)
    N = Ref{Csize_t}()
    ptr = API.LLVMOrcMaterializationResponsibilityGetRequestedSymbols(mr, N)
    syms = [LLVMSymbol(ref, mr.library) for ref in Base.unsafe_wrap(Array, ptr, N[])]
    API.LLVMOrcDisposeSymbols(mr.library, ptr)
    return syms
end

Base.eltype(::Type{MaterializationResponsibilityRequestedSymbolSet}) = LLVMSymbol

Base.length(set::MaterializationResponsibilityRequestedSymbolSet) =
    length(collect_requested_symbols(set.mr))

# fetch the names once per iteration, as LLVM only provides a copy of all of them
function Base.iterate(set::MaterializationResponsibilityRequestedSymbolSet,
                      state=(collect_requested_symbols(set.mr), 1))
    syms, i = state
    i > length(syms) && return nothing
    return syms[i], (syms, i + 1)
end

abstract type AbstractMaterializationUnit end

"""
    MaterializationUnit

A unit that promises to define a set of symbols, and that materializes their definitions
when one of them is looked up, as created by [`absolute_symbols`](@ref) and
[`lazy_reexports`](@ref) (see [`CustomMaterializationUnit`](@ref) for units implemented
in Julia).

A unit is consumed by adding it to a JITDylib with [`define!`](@ref); otherwise, it needs
to be disposed of using `dispose`, which does nothing once it has been consumed.
"""
mutable struct MaterializationUnit <: AbstractMaterializationUnit
    ref::API.LLVMOrcMaterializationUnitRef
    const library::Library
    owned::Bool

    function MaterializationUnit(ref::API.LLVMOrcMaterializationUnitRef;
                                 library::Library=LLVM.library())
        ref == C_NULL && throw(UndefRefError())
        mark_alloc(new(ref, library, true))
    end
end

argument_library(mu::MaterializationUnit) = mu.library
Base.unsafe_convert(::Type{API.LLVMOrcMaterializationUnitRef}, mu::MaterializationUnit) =
    check_owned(mu).ref

consume!(mu::MaterializationUnit) = consume_owned!(mu)

dispose(mu::MaterializationUnit) = dispose_owned(API.LLVMOrcDisposeMaterializationUnit, mu)

"""
    define!(jd::JITDylib, mu)

Add the materialization unit `mu` to `jd`, which takes ownership of it. The unit is
consumed even if this throws: on failure (e.g., because one of its symbols is already
defined in `jd`) it is disposed of before the error is rethrown as an
[`LLVMException`](@ref).
"""
function define!(jd::JITDylib, mu::AbstractMaterializationUnit)
    check_library(jd.library, materialization_unit(mu))
    ref = consume!(materialization_unit(mu))
    err = API.LLVMOrcJITDylibDefine(jd, ref)
    if err != C_NULL
        # on failure, ownership of the materialization unit stays with us
        API.LLVMOrcDisposeMaterializationUnit(jd.library, ref)
        throw(convert(LLVMException, LLVMError(err, jd.library)))
    end
    return
end

materialization_unit(mu::MaterializationUnit) = mu


mutable struct CustomMaterializationUnit <: AbstractMaterializationUnit
    materialize
    discard
    exception::Union{Nothing,Tuple{Any,Vector}}
    mu::MaterializationUnit
    function CustomMaterializationUnit(materialize, discard)
        new(materialize, discard, nothing)
    end
end
Base.cconvert(::Type{API.LLVMOrcMaterializationUnitRef}, mu::CustomMaterializationUnit) = mu.mu
materialization_unit(mu::CustomMaterializationUnit) = mu.mu
dispose(mu::CustomMaterializationUnit) = dispose(mu.mu)

# LLVM only holds a raw pointer to custom materialization units, so root them until LLVM
# either materializes or destroys them.
const CUSTOM_MU_ROOTS = Base.IdSet{CustomMaterializationUnit}()
const CUSTOM_MU_LOCK = ReentrantLock()

function check_callback_error!(mu::CustomMaterializationUnit)
    exception = _take_callback_exception!(mu)
    exception === nothing && return nothing
    err, bt = exception
    throw(CallbackException("ORC materialization unit", err, bt))
end

function __materialize(ctx::Ptr{Cvoid}, mr::API.LLVMOrcMaterializationResponsibilityRef)
    mu = Base.unsafe_pointer_to_objref(ctx)::CustomMaterializationUnit
    return library!(mu.mu.library) do
        responsibility = MaterializationResponsibility(mr)
        try
            mu.materialize(responsibility)
        catch err
            _capture_callback_exception!(mu, err)
            # only fail materialization if the responsibility wasn't handed off already
            if responsibility.owned
                responsibility.owned = false
                API.LLVMOrcMaterializationResponsibilityFailMaterialization(mr)
                API.LLVMOrcDisposeMaterializationResponsibility(mr)
            end
        finally
            # LLVM does not call the destroy callback for materialized units
            @lock CUSTOM_MU_LOCK delete!(CUSTOM_MU_ROOTS, mu)
        end
        nothing
    end
end

function __discard(ctx::Ptr{Cvoid}, jd::API.LLVMOrcJITDylibRef, symbol::API.LLVMOrcSymbolStringPoolEntryRef)
    mu = Base.unsafe_pointer_to_objref(ctx)::CustomMaterializationUnit
    return library!(mu.mu.library) do
        try
            mu.discard(JITDylib(jd), LLVMSymbol(symbol))
        catch err
            # ORC's discard callback has no failure return. Preserve the exception
            # on the owned materialization unit for a later Julia-side check.
            _capture_callback_exception!(mu, err)
        end
        nothing
    end
end

function __destroy(ctx::Ptr{Cvoid})
    mu = Base.unsafe_pointer_to_objref(ctx)::CustomMaterializationUnit
    @lock CUSTOM_MU_LOCK delete!(CUSTOM_MU_ROOTS, mu)
    nothing
end

"""
    CustomMaterializationUnit(name, symbols, materialize, discard; init=nothing)

Create a materialization unit that promises to define `symbols`, a collection of
`name => flags` pairs mapping each [`LLVMSymbol`](@ref) to its [`SymbolFlags`](@ref).
Add it to a JITDylib with [`define!`](@ref).

When any of these symbols is looked up, `materialize(mr)` is called with a
`MaterializationResponsibility` for the symbols, which it should fulfill, e.g., by
generating IR and emitting it with `emit!(layer, mr, tsm)`; its
[`requested_symbols`](@ref LLVM.MaterializationResponsibility) property tells which symbols were
requested. If a symbol is overridden by another definition before it was materialized,
`discard(jd, name)` is called instead.

Like other [`MaterializationUnit`](@ref)s, the unit is consumed by [`define!`](@ref), and
needs to be disposed of otherwise. Its callbacks stay rooted until LLVM materializes or
destroys the unit.

If `materialize` throws, materialization of the symbols fails, and lookups report an LLVM
error. Retrieve the original exception by calling [`check_callback_error!`](@ref) on the
unit. An exception in `discard` is only reported that way.

The unit takes ownership of the symbol names. `init` can be used to specify an
initializer symbol (an [`LLVMSymbol`](@ref)), which needs to be one of the `symbols`,
with flags that have `materialization_side_effects_only` set. The unit takes ownership of
an additional reference to it.
"""
function CustomMaterializationUnit(name, symbols::Union{AbstractVector{<:Pair},AbstractDict},
                                   materialize, discard;
                                   init::Union{Nothing,LLVMSymbol}=nothing)
    # validate everything before taking ownership of the names
    lib = check_symbol_names([first(pair) for pair in symbols])
    init === nothing || check_library(lib, init)
    pairs = API.LLVMOrcCSymbolFlagsMapPair[
        API.LLVMOrcCSymbolFlagsMapPair(sym, convert(API.LLVMJITSymbolFlags,
                                                    check_symbol_flags(flags)))
        for (sym, flags) in symbols]
    if init !== nothing
        # LLVM asserts that the initializer is one of the symbols, and requires it to
        # only have side effects
        i = findfirst(pair -> first(pair) == init, collect(symbols))
        i === nothing &&
            throw(ArgumentError("the initializer symbol needs to be one of the symbols"))
        last(collect(symbols)[i]).materialization_side_effects_only ||
            throw(ArgumentError("the initializer symbol needs to be materialization_side_effects_only"))
    end
    init_ref = init === nothing ? API.LLVMOrcSymbolStringPoolEntryRef(C_NULL) : init.ref

    this = CustomMaterializationUnit(materialize, discard)
    # LLVM doesn't call back before the unit is defined or disposed of, so only root the
    # unit once it has been created, so that a failure to create it doesn't leak the root
    ref = API.LLVMOrcCreateCustomMaterializationUnit(
        lib,
        name,
        Base.pointer_from_objref(this), # escaping this, rooted in CUSTOM_MU_ROOTS below
        pairs,
        length(pairs),
        init_ref,
        @cfunction(__materialize, Cvoid, (Ptr{Cvoid}, API.LLVMOrcMaterializationResponsibilityRef)),
        @cfunction(__discard, Cvoid, (Ptr{Cvoid}, API.LLVMOrcJITDylibRef, API.LLVMOrcSymbolStringPoolEntryRef) ),
        @cfunction(__destroy, Cvoid, (Ptr{Cvoid},))
    )
    @lock CUSTOM_MU_LOCK push!(CUSTOM_MU_ROOTS, this)
    this.mu = MaterializationUnit(ref; library=lib)
    return this
end

"""
    absolute_symbols(name => address, ...)
    absolute_symbols(name => (address, flags), ...)
    absolute_symbols(pairs)

Create a materialization unit that defines each symbol `name` (a [`LLVMSymbol`](@ref))
at a fixed `address` (a pointer, integer, or [`OrcTargetAddress`](@ref)), e.g., to make
host functions or data available to JIT-compiled code. Symbols default to being exported;
pass [`SymbolFlags`](@ref) to change that (absolute symbols have an address, so they can't
be `materialization_side_effects_only`). The pairs can also be passed as a collection,
e.g., a vector or a dictionary.

The unit takes ownership of the symbol names, and should be added to a JITDylib using
[`define!`](@ref):

```julia
define!(jd, absolute_symbols(mangle(lljit, "counter") => pointer(counter)))
```
"""
absolute_symbols(pair::Pair{LLVMSymbol}, pairs::Pair{LLVMSymbol}...) =
    absolute_symbols([pair, pairs...])

function absolute_symbols(pairs::Union{AbstractVector{<:Pair},AbstractDict})
    # validate everything before taking ownership of the names
    lib = check_symbol_names([first(pair) for pair in pairs])
    symbols = API.LLVMOrcCSymbolMapPair[]
    for (sym, def) in pairs
        address, flags = def isa Tuple{Any,Any} ? def : (def, SymbolFlags())
        # LLVM asserts when resolving such symbols
        check_symbol_flags(flags).materialization_side_effects_only &&
            throw(ArgumentError("absolute symbols can't be materialization_side_effects_only"))
        push!(symbols, API.LLVMOrcCSymbolMapPair(sym, API.LLVMJITEvaluatedSymbol(
            target_address(address), convert(API.LLVMJITSymbolFlags,
                                             check_symbol_flags(flags)))))
    end
    MaterializationUnit(API.LLVMOrcAbsoluteSymbols(lib, symbols, length(symbols)); library=lib)
end

target_address(ptr::Ptr) = API.LLVMOrcJITTargetAddress(reinterpret(UInt, ptr))
target_address(addr::Integer) = API.LLVMOrcJITTargetAddress(addr)
target_address(addr::OrcTargetAddress) = addr.ptr
target_address(addr) = throw(ArgumentError(
    "symbol addresses must be pointers, integers or OrcTargetAddresses, got a $(typeof(addr))"))

@checked struct IndirectStubsManager
    ref::API.LLVMOrcIndirectStubsManagerRef
    library::Library
end
IndirectStubsManager(ref::API.LLVMOrcIndirectStubsManagerRef) =
    IndirectStubsManager(ref, library())

argument_library(x::IndirectStubsManager) = x.library
Base.unsafe_convert(::Type{API.LLVMOrcIndirectStubsManagerRef}, ism::IndirectStubsManager) = ism.ref

"""
    LocalIndirectStubsManager(triple)
    LocalIndirectStubsManager(f, triple)

Create a manager of indirect stubs for the current process, as used by
[`lazy_reexports`](@ref). Needs to be disposed of using `dispose`, or by using the
do-block form, after the last call of a stub it manages.
"""
function LocalIndirectStubsManager(triple)
    ref = API.LLVMOrcCreateLocalIndirectStubsManager(triple)
    IndirectStubsManager(ref)
end

LocalIndirectStubsManager(f::Core.Function, triple) =
    with_disposal(f, LocalIndirectStubsManager(triple))

function dispose(ism::IndirectStubsManager)
    API.LLVMOrcDisposeIndirectStubsManager(ism)
end

@checked mutable struct LazyCallThroughManager
    ref::API.LLVMOrcLazyCallThroughManagerRef
    library::Library
end
LazyCallThroughManager(ref::API.LLVMOrcLazyCallThroughManagerRef) =
    LazyCallThroughManager(ref, library())

argument_library(x::LazyCallThroughManager) = x.library
Base.unsafe_convert(::Type{API.LLVMOrcLazyCallThroughManagerRef}, lcm::LazyCallThroughManager) = lcm.ref

"""
    LocalLazyCallThroughManager(triple, es::ExecutionSession)
    LocalLazyCallThroughManager(f, triple, es::ExecutionSession)

Create a manager of lazy call-throughs for the current process, as used by
[`lazy_reexports`](@ref). Needs to be disposed of using `dispose`, or by using the
do-block form, after the last call of a stub that uses it.
"""
function LocalLazyCallThroughManager(triple, es)
    ref = Ref{API.LLVMOrcLazyCallThroughManagerRef}()
    @check es.library API.LLVMOrcCreateLocalLazyCallThroughManager(triple, es, C_NULL, ref)
    LazyCallThroughManager(ref[], es.library)
end

LocalLazyCallThroughManager(f::Core.Function, triple, es) =
    with_disposal(f, LocalLazyCallThroughManager(triple, es))

function dispose(lcm::LazyCallThroughManager)
    API.LLVMOrcDisposeLazyCallThroughManager(lcm)
end

"""
    lazy_reexports(lctm, ism, source_jd, aliases)

Create a materialization unit that defines lazy reexports of symbols in `source_jd`.
`aliases` is a collection of `alias => target` or `alias => (target, flags)` pairs of
[`LLVMSymbol`](@ref)s, with [`SymbolFlags`](@ref) that default to an exported and
callable symbol. Lazy reexports need to be callable.

Looking up an alias does not materialize its target. Instead, the alias resolves to a stub
(managed by the indirect stubs manager `ism`) that calls into the lazy call-through manager
`lctm` the first time it is called, which then looks up the target and updates the stub.
Both managers must stay alive for as long as the stubs can be called.

The unit takes ownership of one reference for each occurrence of a name: when multiple
aliases share a target, retain the target an additional time for every extra alias.
"""
function lazy_reexports(lctm::LazyCallThroughManager, ism::IndirectStubsManager,
                        jd::JITDylib, aliases::Union{AbstractVector{<:Pair},AbstractDict})
    # validate everything before taking ownership of the names
    names = [first(pair) for pair in aliases]
    check_symbol_names(names, "alias")
    check_library(jd.library, lctm, ism, names...)
    entries = API.LLVMOrcCSymbolAliasMapPair[]
    for (alias, def) in aliases
        target, flags = def isa Tuple{Any,Any} ? def : (def, SymbolFlags(callable=true))
        target isa LLVMSymbol ||
            throw(ArgumentError("alias targets must be LLVMSymbols, got a $(typeof(target))"))
        check_library(jd.library, target)
        # LLVM asserts that lazy reexports are callable
        check_symbol_flags(flags).callable ||
            throw(ArgumentError("lazy reexports must be callable"))
        push!(entries, API.LLVMOrcCSymbolAliasMapPair(alias,
            API.LLVMOrcCSymbolAliasMapEntry(target, convert(API.LLVMJITSymbolFlags, flags))))
    end
    MaterializationUnit(API.LLVMOrcLazyReexports(lctm, ism, jd, entries, length(entries));
                        library=jd.library)
end


# JuliaOJIT

@vocabulary ORC JuliaOJIT

execution_session(jljit::JuliaOJIT) =
    ExecutionSession(API.JLJITGetLLVMOrcExecutionSession(jljit), julia_library)

@property JuliaOJIT execution_session

function mangle(jljit::JuliaOJIT, name)
    entry = API.JLJITMangleAndIntern(jljit, name)
    return LLVMSymbol(entry, julia_library)
end

# Julia 1.14 (JuliaLang/julia#60988) replaced the JITDylib that was shared by all users of
# the JIT with JITDylibs that are created on demand
const JLJIT_CREATES_DYLIBS = VERSION >= v"1.14.0-DEV.2171"

"""
    JITDylib(jljit::JuliaOJIT, name::AbstractString)

Create a new JITDylib in Julia's JIT. Its name starts with `name` (which can be empty),
followed by a unique suffix, so every call creates a new JITDylib, even for the same
`name`; the names of the symbols in it are not changed. Code in it can use Julia's
symbols, but its own symbols are not visible to other code.

This requires Julia 1.14 or later; on older versions, Julia's JIT only supports a single
JITDylib, which is shared by all users of the JIT: see the `external_dylib` property of
[`JuliaOJIT`](@ref).
"""
function JITDylib(jljit::JuliaOJIT, name::AbstractString)
    @static if JLJIT_CREATES_DYLIBS
        JITDylib(API.JLJITCreateJITDylib(jljit, String(name)), julia_library)
    else
        error("Julia's JIT can only create JITDylibs on Julia 1.14 and later; on Julia $VERSION, use the shared `jljit.external_dylib` instead")
    end
end

@public supports_jit_dylib_creation

"""
    LLVM.supports_jit_dylib_creation(jljit::JuliaOJIT)

Check whether Julia's JIT supports creating JITDylibs with
[`JITDylib(jljit, name)`](@ref JITDylib(::JuliaOJIT, ::AbstractString)), which is the case
since Julia 1.14. Otherwise, use the JITDylib that is shared by all users of the JIT,
`jljit.external_dylib`.
"""
supports_jit_dylib_creation(::JuliaOJIT) = JLJIT_CREATES_DYLIBS

function external_dylib(jljit::JuliaOJIT)
    @static if JLJIT_CREATES_DYLIBS
        error("Julia's JIT doesn't have a shared external JITDylib on Julia $VERSION; create one using `JITDylib(jljit, name)` instead")
    else
        JITDylib(API.JLJITGetExternalJITDylib(jljit), julia_library)
    end
end

@property JuliaOJIT external_dylib

"""
    add!(jljit::JuliaOJIT, jd::JITDylib, obj::MemoryBuffer)
    add!(jljit::JuliaOJIT, jd::JITDylib, tsm::ThreadSafeModule)

Add an object file or IR module to `jd` in Julia's JIT. The object or module is consumed,
even if adding it fails.
"""
function add!(jljit::JuliaOJIT, jd::JITDylib, obj::MemoryBuffer)
    check_library(julia_library, jd, obj)
    # consumed, even on failure
    err = API.JLJITAddObjectFile(jljit, jd, consume!(obj))
    @check julia_library err
    return
end

function decorate_module(mod)
    # Add special values used by debuginfo to build the UnwindData table
    # registration for Win64.
    @static if VERSION >= v"1.14.0-DEV.2446"
        @ccall jl_decorate_llvm_module(mod::LLVM.API.LLVMModuleRef)::Cvoid
        return nothing
    end

    # This mirrors `jl_decorate_module` in Julia's src/jitlayers.cpp.
    # TODO: check the triple, not the system
    if Sys.iswindows() && Sys.ARCH == :x86_64 &&
       !contains(String(inline_asm(mod)), "__UnwindData")
        @static if VERSION >= v"1.12.0-DEV.1297"
            # Julia 1.12 (JuliaLang/julia#54841) rewrote the catchjmp asm to use
            # normal relocations and emit a PLT trampoline to __julia_personality.
            # The section used depends on the LLVM version.
            if version(mod) >= v"18"
                section = ".ltext,\"ax\",@progbits"
                offset = ".ltext"
            else
                section = ".text"
                offset = ".text"
            end
            push!(inline_asm(mod), """
                .section $section
                .globl __julia_personality

                .type __UnwindData,@object
                .p2align        2, 0x90
                __UnwindData:
                  .byte 0x09;
                  .byte 4;
                  .byte 2;
                  .byte 0x05;
                  .byte 4;
                  .byte 0x03;
                  .byte 1;
                  .byte 0x50;
                  .int __catchjmp - $offset;
                .size __UnwindData, 12

                .type __catchjmp,@function
                .p2align        2, 0x90
                __catchjmp:
                  movabsq \$__julia_personality, %rax
                  jmpq *%rax
                .size __catchjmp, . - __catchjmp
                """)
        else
            # Julia 1.10 and 1.11
            push!(inline_asm(mod), """
                .section .text
                .type   __UnwindData,@object
                .p2align        2, 0x90
                __UnwindData:
                    .zero   12
                    .size   __UnwindData, 12

                    .type   __catchjmp,@object
                    .p2align        2, 0x90
                __catchjmp:
                    .zero   12
                    .size   __catchjmp, 12""")
        end
    end
end

function add!(jljit::JuliaOJIT, jd::JITDylib, tsm::ThreadSafeModule)
    check_library(julia_library, jd, tsm)
    check_consumable(tsm)
    # Julia's debug info expects certain symbols to be present
    tsm() do mod
        decorate_module(mod)
    end
    # consumed, even on failure
    err = API.JLJITAddLLVMIRModule(jljit, jd, consume!(tsm))
    @check julia_library err
    return
end

function lookup(jljit::JuliaOJIT, jd::JITDylib, name, external_jd_only=false)
    check_library(julia_library, jd)
    result = Ref{API.LLVMOrcJITTargetAddress}()
    @static if JLJIT_CREATES_DYLIBS
        @check julia_library API.JLJITJDLookup(jljit, jd, result, name, external_jd_only)
    else
        @check julia_library API.JLJITLookup(jljit, result, name, external_jd_only)
    end
    OrcTargetAddress(result[])
end

@doc """
    lookup(jljit::JuliaOJIT, jd::JITDylib, name, [external_jd_only=false])

Look up the symbol with (unmangled) name `name` in `jd`, and the JITDylibs it links
against, materializing it if necessary.

On Julia versions before 1.14, `jd` is ignored, and the lookup searches all of Julia's
JITDylibs (or only `jljit.external_dylib` if `external_jd_only` is set).
""" lookup(::JuliaOJIT, ::JITDylib, ::Any)

"""
    IRCompileLayer

The layer of Julia's JIT that compiles IR modules, available as the `ir_compile_layer`
property of a [`JuliaOJIT`](@ref), for use with [`emit!`](@ref).
"""
@checked struct IRCompileLayer
    ref::API.LLVMOrcIRCompileLayerRef
    jit
end

Base.unsafe_convert(::Type{API.LLVMOrcIRCompileLayerRef}, il::IRCompileLayer) = il.ref

argument_library(il::IRCompileLayer) = argument_library(il.jit)

function emit!(il::IRCompileLayer, mr::MaterializationResponsibility, tsm::ThreadSafeModule)
    check_consumable(mr)
    check_consumable(tsm)
    check_library(argument_library(il), mr, tsm)
    if il.jit isa JuliaOJIT
        # Julia's debug info expects certain symbols to be present
        tsm() do mod
            decorate_module(mod)
        end
    end
    API.LLVMOrcIRCompileLayerEmit(il, consume!(mr), consume!(tsm))
end

ir_compile_layer(jljit::JuliaOJIT) = IRCompileLayer(API.JLJITGetIRCompileLayer(jljit), jljit)

@property JuliaOJIT ir_compile_layer
