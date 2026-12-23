@testset "libraries" begin

# see test/standalone/libraries.jl for using several libraries
lib = LLVM.library()
@test lib.name === (haskey(ENV, "LLVM_TEST_LIBRARY") ? :test :
                    LLVM.julia_llvm ? :julia : Symbol(:llvm, lib.version.major))
@test LLVM.Library(lib.name) === lib
@test LLVM.version() == lib.version
@test sprint(show, lib) == "LLVM.Library(:$(lib.name))"
@test occursin("LLVM $(lib.version) library :$(lib.name)", sprint(show, MIME"text/plain"(), lib))
@test_throws "No LLVM library is registered as :nonexistent" LLVM.Library(:nonexistent)
@test_throws "reserved" LLVM.register_library!(:julia, lib.path)

@test LLVM.library!(LLVM.library, lib) === lib
@test LLVM.library!(LLVM.library, lib.name) === lib

# objects that own LLVM resources remember their library
@dispose ctx=Context() begin
    @test ctx.library === lib
    @dispose mod=LLVM.Module("foo") builder=IRBuilder() membuf=MemoryBuffer(UInt8[]) begin
        @test mod.library === lib
        @test mod.context.library === lib
        @test builder.library === lib
        @test membuf.library === lib
    end
end

end

@testset "GC-safe calls" begin
    # `jl_gc_unsafe_enter` returns the state that the call runs in: 2 is GC-safe
    @eval gc_state_during_call() =
        $(LLVM.gcsafe_ccall(:(cglobal(:jl_gc_unsafe_enter)), :Int8, [], []))
    @test gc_state_during_call() == 2

    # the call restores the state (`jl_ver_major` doesn't change it)
    @eval function gc_state_after_call()
        $(LLVM.gcsafe_ccall(:(cglobal(:jl_ver_major)), :Cint, [], []))
        ccall(:jl_gc_unsafe_enter, Int8, ())
    end
    @test gc_state_after_call() == 0
end
