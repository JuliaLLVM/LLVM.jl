# an application that depends on LLVM.jl, compiled into a trimmed executable (`juliac
# --trim`), which does not include Julia's LLVM. LLVM.jl's initialization still runs, so it
# has to be verifiable and work without that library, and functions whose IR LLVM.jl
# generates are compiled into the executable. with `--runtime`, the executable also uses
# LLVM at run time (see `runtime_llvm`).
module TrimTest

using LLVM: LLVM, @dispose
using LLVM.Build: add!
using LLVM.Interop: @llvmgenerated
using LLVMGPU_jll: LLVMGPU_jll

# a function that LLVM.jl does not precompile, so its IR is generated when compiling the
# executable
@llvmgenerated builder function add(x::T, y::T)::T where {T<:Integer}
    add!(builder, x, y)
end

# `n` is 40, but not a constant
function generated_code(n::Int)
    add(n, 2) == 42 || return false
    add(UInt16(n), UInt16(2)) == 0x002a || return false

    buf = Int[1, 2, 3]
    GC.@preserve buf begin
        ptr = reinterpret(Core.LLVMPtr{Int,0}, pointer(buf))
        unsafe_store!(ptr, unsafe_load(ptr, 2) + 40, 3)
    end
    return buf[3] == 42
end

# using LLVM at run time requires a standalone library that the executable bundles, like
# that of LLVMGPU_jll (as an artifact), since Julia's LLVM isn't available. selecting a
# library other than Julia's uses a scoped value, which trimmed executables only support
# from Julia 1.14 on (JuliaLang/julia#62730). this part is compiled into the executable
# whenever it is supported, but only runs with `--runtime`, as it needs an LLVMGPU_jll that
# was built from a compatible version of LLVMExtra.
@static if VERSION >= v"1.14.0-"
function runtime_llvm()
    lib = LLVM.register_library!(:gpu, LLVMGPU_jll.libLLVMGPU_path::String)
    LLVM.library!(lib) do
        # the remarks of the inliner are collected using a callback
        LLVM.clopts("-pass-remarks=inline")
        remarks = LLVM.Remark[]
        @dispose ctx=LLVM.Context() begin
            mod = parse(LLVM.Module, """
                define internal i32 @g(i32 %x) {
                  %y = add i32 %x, 0
                  ret i32 %y
                }

                define i32 @f(i32 %x) {
                  %y = call i32 @g(i32 %x)
                  ret i32 %y
                }""")
            LLVM.verify(mod)

            @dispose pb=LLVM.PassBuilder(; remarks=r -> push!(remarks, r)) begin
                LLVM.add!(pb, "inline,function(instcombine)")
                LLVM.run!(pb, mod)
            end
            LLVM.verify(mod)
            ir = string(mod)
            LLVM.dispose(mod)
            print(Core.stdout, ir)
            occursin("ret i32 %x", ir) && !occursin("add", ir) || return false
        end
        remark = only(remarks)
        println(Core.stdout, remark.message)
        return remark.pass_name == "inline" && remark.function_name == "f"
    end
end
else
function runtime_llvm()
    println(Core.stderr, "Using LLVM at run time requires Julia 1.14")
    return false
end
end

# a package that sets up Julia's LLVM when it is loaded skips that in the executable, which
# doesn't include that library, but the code still has to be verifiable. this includes
# passing a library explicitly, as selecting it using a scoped value requires Julia 1.14.
function setup_julia_llvm()
    lib = LLVM.Library(:julia)
    LLVM.InitializeAllTargets(lib)
    LLVM.InitializeAllTargetInfos(lib)
    LLVM.InitializeAllTargetMCs(lib)
    LLVM.InitializeAllAsmPrinters(lib)
    LLVM.InitializeAllAsmParsers(lib)
    @dispose jljit=LLVM.JuliaOJIT() begin
        jd = @static if VERSION >= v"1.14.0-DEV.2171"
            something(LLVM.lookup_dylib(jljit.execution_session, "JuliaGlobals"))
        else
            jljit.external_dylib
        end
        name = LLVM.mangle(jljit, "trimtest_symbol")
        LLVM.define!(jd, LLVM.absolute_symbols(name => Ptr{Cvoid}(1)))
        LLVM.lookup(jljit, jd, "trimtest_symbol")
    end
    return
end

function @main(args::Vector{String})
    runtime = "--runtime" in args
    Base.libllvm_path() === nothing || setup_julia_llvm()
    generated_code(40 + length(args) - runtime) || return 1
    runtime && (runtime_llvm() || return 1)
    println(Core.stdout, "Hello from a trimmed executable!")
    return 0
end

end
