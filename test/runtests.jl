include("setup.jl")

# with `LLVM_TEST_LIBRARY` set to the path of a standalone library (e.g., built by
# `deps/build_standalone.jl`), the tests use that library next to the default one, e.g.,
# LLVM 23 next to the LLVM 15 of Julia 1.10. this checks that LLVM.jl uses the version of the
# library in use, and not the one it was compiled for.
test_library = let path = get(ENV, "LLVM_TEST_LIBRARY", "")
    isempty(path) ? LLVM.library() : LLVM.register_library!(:test, path)
end

using InteractiveUtils
@info "System information:\n" * sprint(io->versioninfo(io))

ctx_typed_pointers = Context(; library=test_library) do ctx
    supports_typed_pointers(ctx)
end
julia_typed_pointers = let
    ir = sprint(io->code_llvm(io, unsafe_load, Tuple{Ptr{Int}}))
    if occursin(r"load i64, i64\* .+, align 1", ir)
        true
    elseif occursin(r"load i64, ptr .+, align 1", ir)
        false
    else
        error("could not determine whether Julia uses typed pointers")
    end
end
@info "Pointer settings: Julia uses $(julia_typed_pointers ? "typed" : "opaque") pointers, default contexts use $(ctx_typed_pointers ? "typed" : "opaque") pointers"

test_library === LLVM.julia_library ||
    @info "Using LLVM $(test_library.version) from $(test_library.path) instead of Julia's"
LLVM.library!(has_native_target, test_library) ||
    @info "The LLVM library has no native target, so tests that compile code for the host are skipped"
@info "Debug settings: typecheck = $(LLVM.typecheck_enabled), memcheck = $(LLVM.memcheck_enabled)"


LLVM.library!(test_library) do
@testset "LLVM" verbose=true begin

include("essential.jl")
include("libraries.jl")
include("support.jl")
include("enums.jl")
include("core.jl")
include("properties.jl")
include("strings.jl")
include("linker.jl")
include("instructions.jl")
include("insertion.jl")
include("atomics.jl")
include("buffer.jl")
include("analysis.jl")
include("range.jl")
include("passes.jl")
include("execution.jl")
include("target.jl")
include("targetmachine.jl")
include("datalayout.jl")
include("debuginfo.jl")
include("util.jl")
include("documentation.jl")
if julia_llvm_in_use()
    # integration with Julia's code generator, which requires Julia's LLVM
    include("interop.jl")
else
    @testset "integration with Julia's code generator" begin
        @test_throws "requires the LLVM library that Julia uses" LLVM.JuliaOJIT()
        @test_throws "requires the LLVM library that Julia uses" LLVM.Interop.JuliaPipeline()
        # Julia's code generator lowers types with Julia's LLVM, after which they are
        # rebuilt in the active context
        @dispose ctx=Context() begin
            typ = convert(LLVMType, Tuple{Int32,Float32})
            @test LLVM.context(typ) == ctx
            @test string(typ) == "{ i32, float }"
        end
        # code for Julia's code generator is generated with Julia's LLVM
        @test LLVM.Interop.generate_llvmcall(Int, Tuple{Int}, :x) do builder, x
            x
        end isa Expr
        @test !("RemoveNI" in LLVM.module_passes())
    end
end
include("orc.jl")
include("disasm.jl")
if julia_llvm_in_use()
    include("jljit.jl")
end
# compiling and running code for the host needs a native target
if has_native_target()
    include("Kaleidoscope.jl")
end
include("examples.jl")
include("aqua.jl")

# captured variables that get boxed (`Core.Box`) lose their type
if isdefined(Test, :detect_closure_boxes)
    @testset "closure boxes" begin
        @test Test.detect_closure_boxes(LLVM) == []
    end
end

# the C API wrappers don't specialize on their arguments, so they need to be inlined for
# their argument conversions to happen with the caller's argument types
@testset "inlined wrappers" begin
    wrapper_files = ("libLLVM.jl", "libLLVM_extra.jl", "libLLVM_julia.jl")
    not_inlined = Method[]
    for name in names(LLVM.API; all=true)
        isdefined(LLVM.API, name) || continue
        f = getfield(LLVM.API, name)
        f isa Base.Function || continue
        for m in methods(f)
            basename(string(m.file)) in wrapper_files || continue
            Base.uncompressed_ast(m).inlining == 1 || push!(not_inlined, m)
        end
    end
    @test not_inlined == []
end

# packages extend functions like `show(::IO, ::Type)` for their own types, which should not
# invalidate code that uses LLVM.jl, e.g., just because that prints types in error messages. such
# invalidations happen when the types of LLVM objects are not known, so compile functions that use
# containers of them. this uses a fresh process, as the new methods affect all code. the debug
# checks print types too, so this only holds without them.
if !LLVM.typecheck_enabled && !LLVM.memcheck_enabled
@testset "invalidations by methods of other packages" begin
    (; out, err, success) = execute_code(raw"""
        const Values = Vector{LLVM.Value}
        const Ranges = Vector{LLVM.ConstantRange}
        constant_array = ((types, data) -> ConstantArray(types[1], data[1]),
                          (Vector{LLVMType}, Vector{Any}))
        attribute_value = (attrs -> attrs[1].value, (Vector{LLVM.Attribute},))
        metadata_range = (mds -> LLVM.ConstantRange(mds[1]), (Vector{LLVM.MDNode},))
        functions = [
            "attribute value" => attribute_value,
            "metadata range" => metadata_range,
            "add!" => ((pb, passes) -> LLVM.add!(pb, passes[1]),
                       (LLVM.PassBuilder, Vector{Any})),
            "show enum" => ((io, x) -> show(io, x), (IOBuffer, LLVM.API.LLVMValueKind)),
            "SelectInst" => (vals -> LLVM.SelectInst(vals[1], vals[2], vals[3]), (Values,)),
            "show" => ((types, vals) -> string(types[1], vals[1]), (Vector{LLVMType}, Values)),
            "wrapper" => (mod -> LLVM.triple(mod), (LLVM.Module,)),
            "conversion" => (T -> convert(LLVMType, T), (DataType,)),
            "getproperty" => (vals -> vals[1].foo, (Values,)),
            "operands" => ((users, vals) -> users[1].operands[1] = vals[1],
                           (Vector{LLVM.User}, Values)),
            "replace_uses!" => ((users, vals) -> replace_uses!(users[1], vals[1], vals[2]),
                                (Vector{LLVM.User}, Values)),
            "ConstantDataArray" => (data -> ConstantDataArray(data), (Vector{UInt8},)),
            "check_layout" => (types -> LLVM.check_layout(types[1], LLVM.API.LLVMValueRef),
                               (Vector{DataType},)),
            "parse" => (strs -> parse(LLVM.Module, strs[1]), (Vector{AbstractString},)),
            "generate_julia_llvmcall" =>
                ((f, types, args, what) ->
                    LLVM.Interop.generate_julia_llvmcall(f, types[1], types[2], args, what),
                 (Function, Vector{Any}, Vector{Any}, String)),
            "emit_return!" =>
                ((builder, f, vals, types, what) ->
                    LLVM.Interop.emit_return!(builder, f, vals[1], vals[2], types[1], what),
                 (IRBuilder, LLVM.Function, Vector{Any}, Vector{LLVMType}, String)),
            "read-only property" => ((vals, x) -> vals[1].context = x, (Values, Bool)),
            "remap_instructions!" =>
                ((f, vmap, types) ->
                    LLVM.remap_instructions!(f, vmap; identity_md=types[1]),
                 (LLVM.Function, LLVM.ValueMap, Vector{DataType})),
            "alignment_assumption!" =>
                ((builder, vals, align) ->
                    LLVM.alignment_assumption!(builder, vals[1], align),
                 (IRBuilder, Values, Int)),
            "ThreadSafeModule" => (tsm -> tsm(identity), (LLVM.ThreadSafeModule,)),
            "JuliaOJIT add!" => ((jit, jd, tsm) -> LLVM.add!(jit, jd, tsm),
                                 (LLVM.JuliaOJIT, LLVM.JITDylib, LLVM.ThreadSafeModule)),
            "Triple" => (strs -> LLVM.Triple(strs[1]), (Vector{AbstractString},)),
            "ArrayType" => ((type, counts) -> LLVM.ArrayType(type, counts[1]),
                            (LLVM.IntegerType, Vector{Any})),
            "loop analyses" => (results -> results[LLVM.MemorySSA],
                                (LLVM.LoopAnalysisResults,)),
            "set_loop_preserved!" =>
                ((ref, preserved, results) ->
                    LLVM.set_loop_preserved!(ref, preserved, results),
                 (LLVM.API.LLVMPreservedAnalysesRef, LLVM.PreservedAnalyses,
                  LLVM.LoopAnalysisResults)),
            "fence!" => ((builder, scope) ->
                             fence!(builder, LLVM.AtomicOrdering.SequentiallyConsistent; scope),
                         (IRBuilder, String)),
        ]
        # the bodies of LLVM.jl's `@llvmgenerated` functions, which are anonymous functions
        # that take the builder, the static parameters and the arguments
        body_types = (IRBuilder, Vector{Any}, Vector{Any})
        bodies = []
        for name in names(LLVM.Interop; all=true)
            startswith(string(name), "#") && isdefined(LLVM.Interop, name) || continue
            T = getfield(LLVM.Interop, name)
            T isa DataType && T <: Base.Function && isdefined(T, :instance) || continue
            any(m -> m.sig === Tuple{T, Any, Any, Any}, methods(T.instance)) || continue
            push!(bodies, "generated function body $name" => (T.instance, body_types))
        end
        length(bodies) >= 4 || error("could not find the bodies of generated functions")
        append!(functions, bodies)
        # the number of words in a range depends on the bit width, which isn't known either
        range_functions = [
            "attribute value" => attribute_value,
            "metadata range" => metadata_range,
            "range from bounds" => ((nbits, x) -> LLVM.ConstantRange(nbits, x, x), (Int, Int)),
            "range from value" => ((nbits, x) -> LLVM.ConstantRange(nbits, x), (Int, Int)),
            "full range" => (nbits -> LLVM.ConstantRange(nbits), (Int,)),
            "known bits" => ((nbits, x) -> LLVM.KnownBits(nbits, x, x), (Int, Int)),
            "range cast" =>
                ((range, nbits) -> LLVM.cast_op(LLVM.Opcode.ZExt, range, nbits),
                 (LLVM.ConstantRange{1}, Int)),
            "range to metadata" =>
                (nbits -> LLVM.MDNode(LLVM.ConstantRange(nbits, 1, 0)), (Int,)),
            "range arithmetic" => (ranges -> ranges[1] + ranges[2], (Ranges,)),
            "range comparison" =>
                (ranges -> LLVM.allowed_icmp_region(LLVM.IntPredicate.ULT, ranges[1]),
                 (Ranges,)),
            "issubset" => (ranges -> issubset(ranges[1], ranges[2]), (Ranges,)),
            "range to known bits" => (ranges -> LLVM.KnownBits(ranges[1]), (Ranges,)),
            "known bits to range" =>
                (bits -> LLVM.ConstantRange(bits[1]), (Vector{LLVM.KnownBits},)),
            "known bits of value" => (vals -> LLVM.KnownBits(vals[1]), (Values,)),
        ]
        function isvalid_code((f, types))
            mi = only(Base.specializations(only(methods(f, types))))
            isdefined(mi, :cache) || return false
            code = mi.cache
            while code.max_world != typemax(UInt)
                isdefined(code, :next) || return false
                code = code.next
            end
            return true
        end
        for (name, (f, types)) in [functions; range_functions;
                                   "ConstantArray" => constant_array]
            precompile(f, types) && isvalid_code((f, types)) || error("$name does not compile")
        end

        struct Style <: Base.BroadcastStyle end
        Base.Broadcast.materialize(::Base.Broadcast.Broadcasted{Style}) = nothing
        isvalid_code(constant_array) || println("ConstantArray after materialize")

        function check_functions(trigger, fns=functions)
            for (name, function_and_types) in fns
                isvalid_code(function_and_types) || println("$name after $trigger")
            end
        end

        check_functions("materialize")

        struct Foo end
        Base.show(io::IO, ::Type{Foo}) = print(io, "Foo")
        check_functions("show")

        Base.convert(::Type{String}, ::Foo) = ""
        check_functions("convert")

        Base.cconvert(::Type{T}, ::Foo) where {T<:Integer} = T(0)
        check_functions("cconvert")

        Base.:(!=)(::Foo, ::Integer) = true
        check_functions("!=")

        # like the method that StaticArrays.jl defines
        struct FakeArray{S,T} end
        Base.unsafe_convert(::Type{Ptr{T}}, ::Base.RefValue{A}) where {S,T,A<:FakeArray{S,T}} =
            Ptr{T}(0)
        check_functions("unsafe_convert")
        check_functions("unsafe_convert", range_functions)

        struct FakeRef{T} <: Ref{T} end
        Base.getindex(::FakeRef{T}) where {T} = T
        check_functions("getindex")

        struct FakeIO <: IO end
        Base.write(::FakeIO, ::Union{String,SubString{String}}) = 0
        check_functions("write")

        Base.:(>=)(::Foo, ::Integer) = false
        check_functions(">=")
        check_functions(">=", range_functions)

        Base.unsafe_convert(::Type{UInt32}, ::Foo) = UInt32(0)
        check_functions("unsafe_convert(UInt32)")""")
    @test success
    success || println(stderr, err)
    @test out == ""
end
end

end
end
