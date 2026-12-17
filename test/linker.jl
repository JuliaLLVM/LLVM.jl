@testset "linker" begin

@dispose ctx=Context() builder=IRBuilder() begin
    mod1 = let
        mod = LLVM.Module("SomeModule")
        ft = LLVM.FunctionType(LLVM.VoidType())
        fn = LLVM.Function(mod, "SomeFunction", ft)

        entry = BasicBlock(fn, "entry")
        position!(builder, LLVM.at_end(entry))

        ret!(builder)

        mod
    end

    mod2 = let
        mod = LLVM.Module("SomeOtherModule")
        ft = LLVM.FunctionType(LLVM.VoidType())
        fn = LLVM.Function(mod, "SomeOtherFunction", ft)

        entry = BasicBlock(fn, "entry")
        position!(builder, LLVM.at_end(entry))

        ret!(builder)

        mod
    end

    link!(mod1, mod2)
    @test haskey(mod1.functions, "SomeFunction")
    @test haskey(mod1.functions, "SomeOtherFunction")
    dispose(mod1)
end

@testset "only_needed" begin
    @dispose ctx=Context() begin
        # `dst` declares (but does not define) `needed`; it does not reference `extra`.
        @dispose dst=parse(LLVM.Module, """
            declare void @needed()
            define void @caller() {
              call void @needed()
              ret void
            }""") begin
            src = parse(LLVM.Module, """
                define void @needed() { ret void }
                define void @extra() { ret void }""")

            link!(dst, src; only_needed=true)

            @test haskey(dst.functions, "caller")
            # `needed` is referenced from `dst`, so it must be linked in (and defined now).
            @test haskey(dst.functions, "needed")
            @test !isempty(dst.functions["needed"].blocks)
            # `extra` is not referenced from `dst`, so it must be skipped.
            @test !haskey(dst.functions, "extra")
        end
    end
end

@testset "override_from_src" begin
    @dispose ctx=Context() begin
        @dispose dst=parse(LLVM.Module, "@glob = global i32 1") begin
            src = parse(LLVM.Module, "@glob = global i32 2")

            link!(dst, src; override_from_src=true)

            glob = dst.globals["glob"]
            init = glob.initializer
            @test convert(Int, init) == 2
        end
    end
end

@testset "warnings" begin
    # linking modules with different data layouts is reported as a warning
    function mismatched(f)
        @dispose ctx=Context() begin
            @dispose dst=parse(LLVM.Module, """
                target datalayout = "e-p:64:64"
                define void @dst() { ret void }""") begin
                src = parse(LLVM.Module, """
                    target datalayout = "e-p:32:32"
                    define void @src() { ret void }""")
                f(ctx, dst, src)
            end
        end
    end

    # by default, warnings are logged
    mismatched() do ctx, dst, src
        @test_logs (:warn, r"different data layouts") link!(dst, src)
    end

    # they can be collected instead
    mismatched() do ctx, dst, src
        result, warnings = @test_logs LLVM.collect_warnings() do
            link!(dst, src)
            :done
        end
        @test result == :done
        @test length(warnings) == 1
        @test occursin("different data layouts", warnings[1])
    end

    # the previous setting is restored, also when nested or when the function throws
    mismatched() do ctx, dst, src
        outer = String[]
        @test LLVM.collect_warnings!(ctx, outer) === nothing
        @test_throws ErrorException LLVM.collect_warnings(() -> error("oops"), ctx)
        _, inner = LLVM.collect_warnings(Returns(nothing), ctx)
        @test isempty(inner)
        @test_logs link!(dst, src)
        @test LLVM.collect_warnings!(ctx, nothing) === outer
        @test length(outer) == 1
    end

    # contexts we did not create have no diagnostic handler
    let foreign_ctx = LLVM.mark_untracked(Context(LLVM.API.LLVMContextCreate()))
        @test LLVM.collect_warnings!(foreign_ctx, String[]) === nothing
        LLVM.API.LLVMContextDispose(foreign_ctx)
    end
end

end
