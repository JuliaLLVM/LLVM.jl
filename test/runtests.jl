include("setup.jl")

using InteractiveUtils
@info "System information:\n" * sprint(io->versioninfo(io))

ctx_typed_pointers = Context() do ctx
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

@info "Debug settings: typecheck = $(LLVM.typecheck_enabled), memcheck = $(LLVM.memcheck_enabled)"


@testset "LLVM" verbose=true begin

include("essential.jl")
include("support.jl")
include("core.jl")
include("linker.jl")
include("instructions.jl")
include("buffer.jl")
include("analysis.jl")
include("passmanager.jl")
include("newpm.jl")
include("pass.jl")
include("execution.jl")
include("target.jl")
include("targetmachine.jl")
include("datalayout.jl")
include("debuginfo.jl")
include("util.jl")
include("interop.jl")
include("orc.jl")
if !Sys.iswindows()
    # XXX: hangs on Windows
    include("jljit.jl")
end
if LLVM.has_oldpm()
    include("transform.jl")
end
include("Kaleidoscope.jl")
include("examples.jl")
include("aqua.jl")

# packages extend `show(::IO, ::Type)`, which should not invalidate code that uses LLVM.jl
# just because that prints types, e.g., in error messages. such invalidations happen when the
# types of LLVM objects are not known, so compile functions that use containers of them. this
# uses a fresh process, as the new method affects all code. the debug checks print types too, so
# this only holds without them.
if !LLVM.typecheck_enabled && !LLVM.memcheck_enabled
@testset "invalidations by show methods for types" begin
    (; out, err, success) = execute_code(raw"""
        const Values = Vector{LLVM.Value}
        functions = [
            "show" => ((types, vals) -> string(types[1], vals[1]), (Vector{LLVMType}, Values)),
            "show instruction" => (insts -> string(insts[1]), (Vector{LLVM.Instruction},)),
            "show attribute" => (attrs -> string(attrs[1]), (Vector{LLVM.Attribute},)),
            "wrapper" => (mod -> triple(mod), (LLVM.Module,)),
            "conversion" => (T -> convert(LLVMType, T), (DataType,)),
            "operands" => ((users, vals) -> operands(users[1])[1] = vals[1],
                           (Vector{LLVM.User}, Values)),
            "ConstantDataArray" => (data -> ConstantDataArray(data), (Vector{UInt8},)),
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
        for (name, (f, types)) in functions
            precompile(f, types) && isvalid_code((f, types)) || error("$name does not compile")
        end

        struct Foo end
        Base.show(io::IO, ::Type{Foo}) = print(io, "Foo")

        for (name, function_and_types) in functions
            isvalid_code(function_and_types) || println(name)
        end""")
    @test success
    success || println(stderr, err)
    @test out == ""
end
end

end
