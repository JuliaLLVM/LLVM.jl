@testset "core" begin

using BFloat16s

struct TestStruct
    x::Bool
    y::Int64
    z::Float16
end

struct AnotherTestStruct
    x::Int
end

struct TestSingleton
end

@testset "context" begin

@test context(; throw_error=false) === nothing

let
    ctx = Context()
    @test context() == ctx
    let ctx2 = Context()
        @test context() == ctx2
        @test ctx !== ctx2
        dispose(ctx2)
    end
    @test context() == ctx
    dispose(ctx)
    @test context(; throw_error=false) === nothing
end

Context() do ctx end

@dispose ctx=Context() begin end

@dispose ctx=Context() begin
    @test supports_typed_pointers(ctx) isa Bool
    if LLVM.version() > v"17"
        @test supports_typed_pointers(ctx) == false
    end
end

# disposing a context during exception unwinding should leak it instead of freeing it,
# so that values captured by the exception (or by test machinery recording it) can still
# be displayed afterwards
let
    val = Ref{Any}()
    @test_throws ErrorException Context() do ctx
        val[] = ConstantInt(Int32(42))
        error("some error")
    end
    @test occursin("42", string(val[]))
end

# `@dispose` should dispose of resources that were already constructed when constructing a
# later one throws, so that the context doesn't remain active (JuliaLLVM/LLVM.jl#429)
Context() do ctx
    @test_throws LLVMException @dispose ctx2=Context() mod=parse(LLVM.Module, UInt8[1,2,3,4]) begin
        error("unreachable")
    end
    @test context() == ctx
end

@test context(; throw_error=false) === nothing

# contexts can be created where tasks cannot switch, e.g., in generated functions or while
# holding a runtime lock, also when another thread is creating or disposing of one at the
# same time. the generator creates a context while another thread holds the registry of
# contexts, and another task is ready to run on the generator's thread, which a task switch
# would switch to (that throws on Julia 1.10 and 1.11).
let (; out, err, success) =
    execute_code("""
        const held = Threads.Atomic{Bool}(false)
        const entering = Threads.Atomic{Bool}(false)
        const contended = Threads.Atomic{Bool}(false)
        spin_until(f, timeout) = (t0 = time(); while !f() && time() - t0 < timeout
                                                   GC.safepoint()
                                               end)
        @generated function context_in_generator()
            contended[] = islocked(LLVM.DIAGNOSTIC_STATES_LOCK)
            entering[] = true
            dispose(LLVM.Context())
            return :(nothing)
        end
        holder = Threads.@spawn Base.@lock LLVM.DIAGNOSTIC_STATES_LOCK begin
            held[] = true
            # hold the lock until the generator is about to take it, and a bit longer
            spin_until(() -> entering[], 60)
            spin_until(() -> false, 0.5)
        end
        spin_until(() -> held[], 60)
        other = Task(() -> nothing)
        other.sticky = true
        schedule(other)
        context_in_generator()
        wait(holder)
        contended[] || error("the generator did not contend for the lock")""";
        env=("JULIA_NUM_THREADS" => "2",))
    @test success
    success || println(err)
end

# constructors that use the active context resolve their C calls statically
@dispose ctx=Context() begin
    @test @inferred(context()) == ctx
    # behind a function barrier, or Julia 1.10 boxes the result of the global call
    # (typecheck verifies the type's kind, which allocates)
    int32_allocs() = @allocated LLVM.Int32Type()
    int32_allocs()
    @test int32_allocs() == 0 skip=LLVM.typecheck_enabled
end

end


@testset "type" begin

@dispose ctx=Context() begin
    typ = LLVM.Int1Type()
    @test typeof(typ.ref) == LLVM.API.LLVMTypeRef                 # untyped

    @test typeof(LLVM.IntegerType(typ.ref)) == LLVM.IntegerType   # type reconstructed
    if LLVM.typecheck_enabled
        @test_throws ErrorException LLVM.FunctionType(typ.ref)    # wrong type
    end
    @test_throws UndefRefError LLVM.FunctionType(LLVM.API.LLVMTypeRef(C_NULL))

    @test typeof(typ.ref) == LLVM.API.LLVMTypeRef
    @test typeof(LLVMType(typ.ref)) == LLVM.IntegerType           # type reconstructed
    @test_throws UndefRefError LLVMType(LLVM.API.LLVMTypeRef(C_NULL))

    @test LLVM.IntType(8).width == 8

    @test issized(LLVM.Int1Type())
    @test !issized(LLVM.VoidType())
    @test !isscalable(LLVM.Int1Type())
    @test_throws ErrorException sizeof(typ)
end

# integer
@dispose ctx=Context() begin
    typ = LLVM.Int1Type()
    @test context(typ) == ctx

    show(devnull, typ)

    @test !isemptytype(typ)
end

if LLVM.version() >= v"23"
    @dispose ctx=Context() begin
        for bits in (8, 32, 128)
            typ = LLVM.ByteType(bits)
            @test typ.width == bits
            @test context(typ) == ctx
            @test LLVMType(typ.ref) isa LLVM.ByteType
            @test issized(typ)
            c = ConstantByte(typ, -1)
            @test c.value_type == typ
            @test Value(c.ref) isa ConstantByte
            if bits <= 64
                @test LLVM.API.LLVMConstByteGetZExtValue(c) == (UInt64(1) << bits) - 1
            end
        end
        @test LLVM.API.LLVMConstByteGetZExtValue(ConstantByte(LLVM.ByteType(8), 0x123)) == 0x23
    end
end

# floating-point
@dispose ctx=Context() begin
    for (T, str) in [(LLVM.HalfType, "half"), (LLVM.BFloatType, "bfloat"),
                     (LLVM.FloatType, "float"), (LLVM.DoubleType, "double"),
                     (LLVM.FP128Type, "fp128"), (LLVM.X86FP80Type, "x86_fp80"),
                     (LLVM.PPCFP128Type, "ppc_fp128")]
        typ = T()
        @test typ isa T
        @test typ isa LLVM.FloatingPointType
        @test isconcretetype(T)
        @test context(typ) == ctx
        @test string(typ) == str
        # type references are wrapped in the concrete type of their kind
        @test LLVMType(Base.unsafe_convert(LLVM.API.LLVMTypeRef, typ)) isa T
        @test endswith(sprint(show, typ), "$(nameof(T))($str)")
    end
    # dispatch on the kind of floating-point type, without comparing with a type that
    # belongs to a specific context
    kind(::LLVM.DoubleType) = :double
    kind(::LLVM.FloatingPointType) = :other
    @test kind(LLVM.DoubleType()) == :double
    @test kind(LLVM.FloatType()) == :other
end

# function
@dispose ctx=Context() begin
    x = LLVM.Int1Type()
    y = [LLVM.Int8Type(), LLVM.Int16Type()]
    ft = LLVM.FunctionType(x, y)
    @test context(ft) == ctx

    @test !isvararg(ft)
    @test ft.return_type == x
    @test ft.parameters == y
    @test_throws BoundsError ft.parameters[3]
end

# sequential
@dispose ctx=Context() begin
    eltyp = LLVM.Int32Type()

    ptrtyp = LLVM.PointerType(eltyp)
    if supports_typed_pointers(ctx)
        @test ptrtyp.element_type == eltyp
    elseif LLVM.version() < v"17"
        @test ptrtyp.element_type === nothing
    else
        @test !hasproperty(ptrtyp, :element_type)
    end

    @test context(ptrtyp) == context(eltyp)

    @test ptrtyp.addrspace == 0

    ptrtyp = LLVM.PointerType(eltyp, 1)
    @test ptrtyp.addrspace == 1
end
@dispose ctx=Context() begin
    eltyp = LLVM.Int32Type()

    arrtyp = LLVM.ArrayType(eltyp, 2)
    @test arrtyp.element_type == eltyp
    @test context(arrtyp) == context(eltyp)
    @test !isemptytype(arrtyp)

    @test arrtyp.length == 2
    # LLVM types are not collections
    @test_throws MethodError length(arrtyp)
end
@dispose ctx=Context() begin
    eltyp = LLVM.Int32Type()

    arrtyp = LLVM.ArrayType(eltyp, 0)
    @test isemptytype(arrtyp)
    @test isemptytype(LLVM.ArrayType(LLVM.StructType(LLVMType[]), 4))
    @test !isemptytype(eltyp)
    @test isemptytype(LLVM.StructType([LLVM.StructType(LLVMType[]), arrtyp]))
    @test !isemptytype(LLVM.StructType([arrtyp, eltyp]))
end
if LLVM.version() >= v"17" && Sys.WORD_SIZE == 64
    # arrays can have more than 2^32 elements
    @dispose ctx=Context() begin
        arrtyp = LLVM.ArrayType(LLVM.Int8Type(), 2^32 + 1)
        @test arrtyp.length == 2^32 + 1
        @test string(arrtyp) == "[4294967297 x i8]"
    end
end
@dispose ctx=Context() begin
    eltyp = LLVM.Int32Type()

    vectyp = LLVM.VectorType(eltyp, 2)
    @test vectyp.element_type == eltyp
    @test context(vectyp) == context(eltyp)

    @test vectyp.length == 2
end
@dispose ctx=Context() begin
    eltyp = LLVM.Int32Type()

    vectyp = LLVM.ScalableVectorType(eltyp, 4)
    @test vectyp isa LLVM.ScalableVectorType
    @test vectyp.element_type == eltyp
    @test vectyp.min_length == 4
    @test context(vectyp) == ctx
    @test string(vectyp) == "<vscale x 4 x i32>"
    @test vectyp != LLVM.VectorType(eltyp, 4)
    @test isscalable(vectyp)
    @test !isscalable(LLVM.VectorType(eltyp, 4))

    # scalable vector types are recognized when encountered
    @dispose mod=parse(LLVM.Module, "declare <vscale x 2 x i64> @f(<vscale x 2 x i64>)") begin
        ft = mod.functions["f"].function_type
        @test ft.return_type isa LLVM.ScalableVectorType
        @test ft.parameters[1] == LLVM.ScalableVectorType(LLVM.Int64Type(), 2)
        @test null(ft.return_type).value_type == ft.return_type
    end
end

# structure
@dispose ctx=Context() begin
    elem = [LLVM.Int32Type(), LLVM.FloatType()]

    let st = LLVM.StructType(elem)
        @test context(st) == ctx
        @test !ispacked(st)
        @test !isopaque(st)
        @test st.name === nothing

        let elem_it = st.elements
            @test eltype(elem_it) == LLVMType

            @test length(elem_it) == length(elem)

            @test first(elem_it) == elem[1]
            @test last(elem_it) == elem[end]
            @test_throws BoundsError elem_it[3]

            i = 1
            for el in elem_it
                @test el == elem[i]
                i += 1
            end

            @test collect(elem_it) == elem
        end
    end

    let st = LLVM.StructType("foo")
        @test st.name == "foo"
        @test isopaque(st)
        elements!(st, elem)
        @test collect(st.elements) == elem
        @test !isopaque(st)
    end

    let st = LLVM.StructType("bar"), lit = LLVM.StructType(elem)
        @test !isliteral(st)
        @test isliteral(lit)
        st.name = "baz"
        @test st.name == "baz"
        @test ctx.types["baz"] == st
        @test !haskey(ctx.types, "bar")
        # names are unique
        other = LLVM.StructType("qux")
        other.name = "baz"
        @test other.name != "baz"
        @test_throws ArgumentError lit.name = "lit"
        # unnamed identified structures
        @test !isliteral(LLVM.StructType(""))
    end
end

# other
@dispose ctx=Context() begin
    typ = LLVM.VoidType()
    @test context(typ) == ctx
end
@dispose ctx=Context() begin
    typ = LLVM.LabelType()
    @test context(typ) == ctx
end
@dispose ctx=Context() begin
    typ = LLVM.MetadataType()
    @test context(typ) == ctx
end
@dispose ctx=Context() begin
    typ = LLVM.TokenType()
    @test context(typ) == ctx
end
@dispose ctx=Context() begin
    typ = LLVM.X86AMXType()
    @test context(typ) == ctx
    @test string(typ) == "x86_amx"
    @test typ == LLVM.X86AMXType()
end
if LLVM.version() < v"20"
    @dispose ctx=Context() begin
        typ = LLVM.X86MMXType()
        @test context(typ) == ctx
        @test string(typ) == "x86_mmx"
        @test typ == LLVM.X86MMXType()
    end
end
# x86_amx types are recognized when encountered
@dispose ctx=Context(; opaque_pointers=true) mod=parse(LLVM.Module, """
        declare x86_amx @llvm.x86.tileloadd64.internal(i16, i16, ptr, i64)""") begin
    f = mod.functions["llvm.x86.tileloadd64.internal"]
    @test f.function_type.return_type isa LLVM.X86AMXType
end

# target extension types
if LLVM.version() >= v"16"
    @dispose ctx=Context() begin
        typ = LLVM.TargetExtType("spirv.Image", [LLVM.VoidType()], [0, 1, 2])
        @test typ isa LLVM.TargetExtType
        @test context(typ) == ctx
        @test typ.name == "spirv.Image"
        @test typ.type_parameters == [LLVM.VoidType()]
        @test typ.int_parameters == [0, 1, 2]
        @test string(typ) == "target(\"spirv.Image\", void, 0, 1, 2)"

        # types are uniqued by name and parameters
        @test typ == LLVM.TargetExtType("spirv.Image", [LLVM.VoidType()], [0, 1, 2])
        @test typ != LLVM.TargetExtType("spirv.Image", [LLVM.VoidType()], [0, 1, 3])
        @test typ != LLVM.TargetExtType("spirv.Image", [LLVM.Int32Type()], [0, 1, 2])

        let typ = LLVM.TargetExtType("spirv.Event")
            @test typ.name == "spirv.Event"
            @test isempty(typ.type_parameters)
            @test isempty(typ.int_parameters)
            @test string(typ) == "target(\"spirv.Event\")"
        end
    end

    # target extension types are recognized when encountered
    @dispose ctx=Context() mod=parse(LLVM.Module, """
            define target("spirv.Event") @f(target("spirv.Image", void, 0, 0, 0, 0, 0, 0, 0) %img) {
              ret target("spirv.Event") poison
            }""") begin
        f = mod.functions["f"]
        ft = f.function_type
        @test ft.return_type isa LLVM.TargetExtType
        @test ft.return_type.name == "spirv.Event"
        img = ft.parameters[1]
        @test img isa LLVM.TargetExtType
        @test img.int_parameters == zeros(Int, 7)
        @test f.parameters[1].value_type == img
        ret = f.entry.terminator
        @test ret.operands[1].value_type == ft.return_type
    end
end

# type iteration
@dispose ctx=Context() begin
    st = LLVM.StructType("SomeType")

    let ts = ctx.types
        @test haskey(ts, "SomeType")
        @test ts["SomeType"] == st

        @test !haskey(ts, "SomeOtherType")
        @test_throws KeyError ts["SomeOtherType"]
    end
end

end


@testset "value" begin

@dispose ctx=Context() builder=IRBuilder() mod=LLVM.Module("SomeModule") begin
    ft = LLVM.FunctionType(LLVM.VoidType(), [LLVM.Int32Type()])
    fn = LLVM.Function(mod, "SomeFunction", ft)

    entry = BasicBlock(fn, "entry")
    position!(builder, LLVM.at_end(entry))
    @test entry.name == "entry"

    typ = LLVM.Int32Type()
    val = alloca!(builder, typ, "foo")
    @test context(val) == ctx
    @test typeof(val.ref) == LLVM.API.LLVMValueRef                # untyped

    @test typeof(LLVM.Instruction(val.ref)) == LLVM.AllocaInst    # type reconstructed
    if LLVM.typecheck_enabled
        @test_throws ErrorException LLVM.Function(val.ref)        # wrong
    end
    @test_throws UndefRefError LLVM.Function(LLVM.API.LLVMValueRef(C_NULL))

    @test typeof(Value(val.ref)) == LLVM.AllocaInst               # type reconstructed
    @test_throws UndefRefError Value(LLVM.API.LLVMValueRef(C_NULL))

    # abstractly-typed values are converted without knowing their concrete type
    vals = Value[val, fn, fn.parameters[1], ConstantInt(Int32(1))]
    @test all(v -> Base.unsafe_convert(LLVM.API.LLVMValueRef, v) === v.ref, vals)
    @test Base.cconvert(Ptr{LLVM.API.LLVMValueRef}, vals) == [v.ref for v in vals]

    # wrapper types need to consist of a single reference
    @eval struct InvalidValue <: LLVM.Value
        ref::LLVM.API.LLVMValueRef
        data::Int
    end
    @test_throws ErrorException LLVM.register(InvalidValue, LLVM.API.LLVMArgumentValueKind)
    @test typeof(Value(fn.parameters[1].ref)) == LLVM.Argument

    show(devnull, val)

    @test val.value_type == LLVM.PointerType(typ)
    @test_throws ErrorException sizeof(val)
    @test val.name == "foo"
    @test !isconstant(val)
    @test !isundef(val)

    val.name = "bar"
    @test val.name == "bar"
end

# usage

@dispose ctx=Context() builder=IRBuilder() mod=LLVM.Module("SomeModule") begin
    ft = LLVM.FunctionType(LLVM.VoidType(), [LLVM.Int32Type()])
    fn = LLVM.Function(mod, "SomeFunction", ft)

    entry = BasicBlock(fn, "entry")
    position!(builder, LLVM.at_end(entry))

    valueinst1 = add!(builder, fn.parameters[1],
                      ConstantInt(Int32(1)))
    @test !isterminator(valueinst1)

    userinst = add!(builder, valueinst1,
                    ConstantInt(Int32(1)))

    # use iteration
    let usepairs = valueinst1.uses
        @test eltype(usepairs) == Use

        usepair = first(usepairs)
        @test usepair.value == valueinst1
        @test usepair.user == userinst

        for _usepair in usepairs
            @test usepair == _usepair
        end

        @test [use.value for use in usepairs] == [valueinst1]
        @test [use.user for use in usepairs] == [userinst]
    end

    valueinst2 = add!(builder, fn.parameters[1],
                    ConstantInt(Int32(2)))

    replace_uses!(valueinst1, valueinst2)
    @test [use.user for use in valueinst2.uses] == [userinst]

    # the users of a value, once per use
    @test eltype(valueinst2.users) == LLVM.User
    @test collect(valueinst2.users) == [userinst]
    twice = mul!(builder, userinst, userinst)
    @test collect(userinst.users) == [twice, twice]
end

# the position of uses in their user
@dispose ctx=Context() begin
    ptr = supports_typed_pointers(ctx) ? "void (i32, i32)*" : "ptr"
    @dispose mod=parse(LLVM.Module, """
        declare void @callee(i32, i32)

        define void @caller(i32 %x, $ptr %f) {
          %y = add i32 %x, 1
          call void %f(i32 %x, i32 %x) [ "deopt"(i32 %x) ]
          invoke void %f(i32 %y, i32 %x) to label %cont unwind label %cont
        cont:
          ret void
        }""") begin
        f = mod.functions["caller"]
        x, fptr = f.parameters
        add, call, invoke = f.entry.instructions

        # the operand index of every use
        for v in (x, fptr), use in v.uses
            @test use.user.operands[use.operand_index] == use.value
        end

        uses_in(v, inst) = filter(use -> use.user == inst, collect(v.uses))
        # x is used twice as an argument and once in an operand bundle
        @test sort([use.argument_index for use in uses_in(x, call)];
                   by=i -> something(i, 0)) == [nothing, 1, 2]
        @test count(iscallee, uses_in(x, call)) == 0
        @test only(uses_in(fptr, call)).argument_index === nothing
        @test iscallee(only(uses_in(fptr, call)))
        @test only(uses_in(x, invoke)).argument_index == 2
        @test iscallee(only(uses_in(fptr, invoke)))
        @test only(uses_in(x, add)).argument_index === nothing
        @test !iscallee(only(uses_in(x, add)))
        @test only(uses_in(x, add)).operand_index == 1
    end
end

# stripping constant offsets
@dispose ctx=Context() begin
    ptr, ptr1 = supports_typed_pointers(ctx) ? ("i8*", "i8 addrspace(1)*") :
                                               ("ptr", "ptr addrspace(1)")
    @dispose mod=parse(LLVM.Module, """
        target datalayout = "e-i64:64-p1:64:64:64:32"
        define void @f($ptr %p, $ptr1 %q, i64 %i) {
          %a = getelementptr inbounds i8, $ptr %p, i64 16
          %b = getelementptr inbounds i8, $ptr %a, i64 -8
          %c = getelementptr i8, $ptr %b, i64 4
          %d = getelementptr inbounds i8, $ptr %c, i64 %i
          %e = getelementptr inbounds i8, $ptr1 %q, i64 4294967295
          ret void
        }""") begin
        dl = mod.datalayout
        f = mod.functions["f"]
        p, q, i = f.parameters
        a, b, c, d, e = collect(f.entry.instructions)[1:5]
        @test LLVM.strip_and_accumulate_constant_offsets(b, dl) == (p, 8)
        @test LLVM.strip_and_accumulate_constant_offsets(b, dl)[2] isa BigInt
        @test LLVM.strip_and_accumulate_constant_offsets(Int8, b, dl) === (p, Int8(8))
        # only inbounds GEPs are stripped by default
        @test LLVM.strip_and_accumulate_constant_offsets(c, dl) == (c, 0)
        @test LLVM.strip_and_accumulate_constant_offsets(c, dl;
                                                         allow_non_inbounds=true) == (p, 12)
        @test LLVM.strip_and_accumulate_constant_offsets(d, dl) == (d, 0)
        @test LLVM.strip_and_accumulate_constant_offsets(p, dl) == (p, 0)
        # the offset has the index width of the address space
        @test LLVM.strip_and_accumulate_constant_offsets(e, dl) == (q, -1)
        @test_throws ArgumentError LLVM.strip_and_accumulate_constant_offsets(i, dl)
    end
end

# looking through in-bounds offsets, and the uses of values in calls and metadata
@dispose ctx=Context(; opaque_pointers=true) begin
    @dispose mod=parse(LLVM.Module, """
        @g = global i32 0
        @a = alias i32, ptr @g

        declare ptr @id(ptr returned)
        declare void @callee(i32, i32)

        define ptr @f(ptr %p, i32 %x, i32 %y, i64 %i) {
          %a = getelementptr inbounds i8, ptr %p, i64 %i
          %b = call ptr @id(ptr %a)
          %c = getelementptr i8, ptr %p, i64 1
          call void @callee(i32 %x, i32 %y) [ "deopt"(i32 %x), "foo"(), "jl_roots"(i32 %y, i32 %x) ]
          %r = call ptr @tail(ptr %p)
          ret ptr %r
        }

        define ptr @tail(ptr %p) {
          %r = musttail call ptr @tail(ptr %p)
          ret ptr %r
        }""") begin
        verify(mod)
        f = mod.functions["f"]
        p, x, y, i = f.parameters
        a, b, c, call = collect(f.entry.instructions)[1:4]

        @test strip_inbounds_offsets(b) == p
        @test strip_pointer_casts(b) == a
        @test strip_inbounds_offsets(c) == c

        uses_in(v, inst) = filter(use -> use.user == inst, collect(v.uses))
        @test sort([use.bundle_index for use in uses_in(x, call)];
                   by=i -> something(i, 0)) == [nothing, 1, 3]
        @test sort([use.bundle_index for use in uses_in(y, call)];
                   by=i -> something(i, 0)) == [nothing, 3]
        @test call.operand_bundles[3].tag == "jl_roots"
        @test only(uses_in(p, c)).bundle_index === nothing

        # replacing the uses of a value in one user
        @test replace_uses!(call, x, y)
        @test isempty(uses_in(x, call))
        @test !replace_uses!(call, x, y)
        @test_throws ArgumentError replace_uses!(mod.globals["g"], ConstantInt(Int32(0)), x)
        ce = const_ptrtoint(mod.globals["g"], LLVM.Int64Type())
        @test_throws ArgumentError replace_uses!(ce, mod.globals["g"], null(LLVM.PointerType()))

        @test !is_used_by_metadata(y)
        Metadata(y)
        @test is_used_by_metadata(y)

        # the musttail call before a return
        tail = mod.functions["tail"]
        @test tail.entry.terminating_musttail_call == first(tail.entry.instructions)
        @test f.entry.terminating_musttail_call === nothing

        # global values of any kind by name
        @test named_value(mod, "f") == f
        @test named_value(mod, "g") == mod.globals["g"]
        @test named_value(mod, "a") isa GlobalAlias
        @test named_value(mod, "nonexistent") === nothing
    end
end

# replacing the uses of a value in the location of a debug intrinsic, which LLVM 19 and later
# parse as a debug record
if LLVM.version() < v"19"
@dispose ctx=Context() mod=parse(LLVM.Module, """
        define void @f(i32 %x, i32 %y) !dbg !5 {
          call void @llvm.dbg.value(metadata i32 %x, metadata !9, metadata !DIExpression()), !dbg !10
          ret void, !dbg !10
        }

        declare void @llvm.dbg.value(metadata, metadata, metadata)

        !llvm.dbg.cu = !{!0}
        !llvm.module.flags = !{!3}

        !0 = distinct !DICompileUnit(language: DW_LANG_C99, file: !1, emissionKind: FullDebug)
        !1 = !DIFile(filename: "test.c", directory: "/tmp")
        !3 = !{i32 2, !"Debug Info Version", i32 3}
        !5 = distinct !DISubprogram(name: "f", scope: !1, file: !1, line: 1, type: !6, unit: !0, spFlags: DISPFlagDefinition)
        !6 = !DISubroutineType(types: !7)
        !7 = !{null}
        !8 = !DIBasicType(name: "int", size: 32, encoding: DW_ATE_signed)
        !9 = !DILocalVariable(name: "v", scope: !5, file: !1, line: 2, type: !8)
        !10 = !DILocation(line: 2, column: 1, scope: !5)
        """) begin
    f = mod.functions["f"]
    x, y = f.parameters
    dbg = first(f.entry.instructions)
    # the location is wrapped in metadata, so it is not an operand of the call
    @test !(x in dbg.operands)
    @test is_used_by_metadata(x)
    @test replace_uses!(dbg, x, y)
    @test occursin("metadata i32 %y", string(dbg))
end
end

# removing dead constant users
@dispose ctx=Context() mod=LLVM.Module("SomeModule") begin
    gv = GlobalVariable(mod, LLVM.Int32Type(), "gv")
    ce = const_addrspacecast(gv, LLVM.PointerType(LLVM.Int32Type(), 1))
    @test collect(gv.users) == [ce]
    @test remove_dead_constant_users!(gv) == gv
    @test isempty(gv.users)

    # constants that are used are kept
    ce = const_addrspacecast(gv, LLVM.PointerType(LLVM.Int32Type(), 1))
    other = GlobalVariable(mod, ce.value_type, "other")
    other.initializer = ce
    remove_dead_constant_users!(gv)
    @test collect(gv.users) == [ce]

    # constant data does not track its users since LLVM 21, which is fine
    remove_dead_constant_users!(ConstantInt(Int32(42)))
end

# users

@dispose ctx=Context() begin
    # operand iteration
    mod = parse(LLVM.Module,  """
        define void @fun1(i32) {
        top:
          %1 = add i32 %0, 1
          ret void
        }

        declare void @fun2()""")
    fun = mod.functions["fun1"]

    for (i, instr) in enumerate(first(fun.blocks).instructions)
        ops = instr.operands
        @test eltype(ops) == Value
        if i == 1
            @test length(ops) == 2
            @test ops[1] == first(fun.parameters)
            @test ops[2] == ConstantInt(LLVM.Int32Type(), 1)
            @test_throws BoundsError ops[3]
        elseif i == 2
            @test length(ops) == 0
            @test collect(ops) == []
        end
    end

    fun = mod.functions["fun2"]

    @test_throws BoundsError first(fun.blocks)
    @test_throws BoundsError last(fun.blocks)
    @test_throws BoundsError fun.blocks[1]

    dispose(mod)
end

# constants

@dispose ctx=Context() begin
    @testset "constants" begin

    typ = LLVM.Int32Type()
    ptrtyp = LLVM.PointerType(typ)

    let val = null(typ)
        @test isnull(val)
    end

    let val = all_ones(typ)
        @test !isnull(val)
    end

    let val = PointerNull(ptrtyp)
        @test isnull(val)
    end

    let val = UndefValue(typ)
        @test isundef(val)
        @test val isa LLVM.Constant
    end

    let val = PoisonValue(typ)
        @test ispoison(val)
        @test val isa LLVM.Constant
    end

    end
end

# scalar
@dispose ctx=Context() begin
    @testset "integer constants" begin

    # manual construction of small values
    let
        typ = LLVM.Int32Type()
        constval = ConstantInt(typ, -1)
        @test convert(Int, constval) == -1
        @test convert(UInt32, constval) == typemax(UInt32)
    end

    # manual construction of large values
    let
        typ = LLVM.Int64Type()
        constval = ConstantInt(typ, BigInt(2)^100-1)
        @test convert(Int, constval) == -1
    end

    # automatic construction
    let
        constval = ConstantInt(UInt32(1))
        @test convert(UInt, constval) == 1
    end
    let
        constval = ConstantInt(false)
        @test constval.value_type == LLVM.Int1Type()
        @test !convert(Bool, constval)

        constval = ConstantInt(true)
        @test convert(Bool, constval)
    end

    # issue #81
    for T in [Int32, UInt32, Int64, UInt64]
        constval = ConstantInt(typemax(T))
        @test convert(T, constval) == typemax(T)
    end

    # values that are wider than 64 bits
    let
        typ = LLVM.IntType(128)
        for val in (Int128(0), Int128(-1), typemin(Int128), typemax(Int128),
                    Int128(2)^100, -Int128(2)^100)
            constval = ConstantInt(typ, val)
            @test convert(Int128, constval) == val
            @test convert(UInt128, constval) == val % UInt128
        end
        @test string(ConstantInt(typ, Int128(-1))) == "i128 -1"
        @test convert(Int128, ConstantInt(typemax(UInt128))) == -1
        @test convert(UInt128, ConstantInt(typemax(UInt128))) == typemax(UInt128)
        @test convert(BigInt, ConstantInt(LLVM.IntType(200), BigInt(2)^150)) == BigInt(2)^150
        # widths that aren't a multiple of 64 bits
        for bits in (65, 100)
            t = LLVM.IntType(bits)
            @test convert(Int128, ConstantInt(t, Int128(-2))) == -2
            @test convert(Int128, ConstantInt(t, -Int128(2)^(bits-1))) == -Int128(2)^(bits-1)
            @test convert(UInt128, ConstantInt(t, Int128(-1))) == UInt128(2)^bits - 1
        end
        @test_throws InexactError convert(Int64, ConstantInt(typ, Int128(2)^100))
    end

    end


    @testset "floating point constants" begin

    let
        typ = LLVM.HalfType()
        c = ConstantFP(typ, Float16(1.1f0))
        @test convert(Float16, c) == Float16(1.1f0)
    end
    let
        typ = LLVM.FloatType()
        c = ConstantFP(typ, 1.1f0)
        @test convert(Float32, c) == 1.1f0
    end
    let
        typ = LLVM.DoubleType()
        c = ConstantFP(typ, 1.1)
        @test convert(Float64, c) == 1.1
    end
    let
        typ = LLVM.BFloatType()
        c = ConstantFP(typ, BFloat16(1.1))
        @test convert(BFloat16, c) == BFloat16(1.1)
        d = ConstantFP(BFloat16(1.1))
        @test convert(BFloat16, d) == BFloat16(1.1)
    end
    let
        typ = LLVM.X86FP80Type()
        c = ConstantFP(typ, 1.1)
        @test convert(Float64, c) == 1.1
    end
    for T in [LLVM.FP128Type, LLVM.PPCFP128Type]
        typ = T()
        c = ConstantFP(typ, 1.1)
        @test convert(Float64, c) == 1.1
    end

    # from and to bit patterns
    for (typ, bits) in [(LLVM.HalfType(), 0x3c00), (LLVM.BFloatType(), 0x3f80),
                        (LLVM.FloatType(), 0x3f800000),
                        (LLVM.DoubleType(), 0x3ff0000000000000),
                        (LLVM.X86FP80Type(), UInt128(0x3fff) << 64 | 0x8000000000000000),
                        (LLVM.FP128Type(), UInt128(0x3fff) << 112),
                        (LLVM.PPCFP128Type(), UInt128(0x3ff0000000000000))]
        c = ConstantFP(typ; bits)
        @test c.value_type == typ
        @test convert(Float64, c) == 1.0
        @test c.bitpattern === bits
        @test ConstantFP(typ, 1.0).bitpattern === bits
        # patterns can be passed using wider integers
        @test ConstantFP(typ; bits=UInt128(bits)).bitpattern === bits
    end
    let
        # full-precision constants of wider types
        bits = 0x3ffb999999999999999999999999999a  # 0.1
        c = ConstantFP(LLVM.FP128Type(); bits)
        @test c.bitpattern == bits
        @test ConstantFP(LLVM.FP128Type(), 0.1).bitpattern != bits
        @check_ir c (LLVM.version() >= v"23" ? "fp128 1.000000e-01" : "fp128 0xL999999999999999A3FFB999999999999")
    end
    let
        # NaN payloads
        c = ConstantFP(LLVM.FloatType(); bits=0x7fa00001)
        @test isnan(convert(Float32, c))
        @test c.bitpattern === 0x7fa00001
    end
    @test_throws ArgumentError ConstantFP(LLVM.HalfType(); bits=0x10000)
    @test_throws ArgumentError ConstantFP(LLVM.X86FP80Type(); bits=UInt128(1) << 80)
    for T in [Float16, Float32, Float64]
        c = ConstantFP(typemax(T))
        @test convert(T, c) == typemax(T)
    end

    end


    @testset "array aggregate constants" begin

    # from Julia values
    let
        vec = Int128[1,2,3,4]
        ca = ConstantArray(vec)
        @test ca isa ConstantArray
        @test length(ca.elements) == 4
        @test ca.elements[1] == ConstantInt(vec[1])
        @test collect(ca.elements) == ConstantInt.(vec)
        @test eltype(ca.elements) == LLVM.Constant
    end
    let
        # LLVM represents aggregates of zeros as a ConstantAggregateZero, whose elements
        # are available too
        ca = ConstantArray(Int[])
        @test ca isa ConstantAggregateZero
        @test isempty(ca.elements)

        ca = ConstantArray(Int[0, 0, 0])
        @test ca isa ConstantAggregateZero
        @test collect(ca.elements) == fill(ConstantInt(0), 3)
    end

    # multidimensional arrays are arrays of arrays
    let
        vec = rand(Int, 2,3,4)
        ca = ConstantArray(vec)
        @test length(ca.elements) == 2
        @test ca.elements[2].value_type == LLVM.ArrayType(LLVM.ArrayType(LLVM.Int64Type(), 4), 3)
        @test ca.elements[2].elements[3].elements[4] == ConstantInt(vec[2,3,4])
    end
    for dims in ((2, 2), (0, 2), (2, 0), (2, 0, 3))
        c = ConstantArray(zeros(Int32, dims))
        @test c.value_type == foldr((n, t) -> LLVM.ArrayType(t, n), dims;
                                      init=LLVM.Int32Type())
        @test length(c.elements) == first(dims)
    end

    # with rows that aren't stored as packed data
    let
        mod = parse(LLVM.Module, "@g = global [2 x [2 x i32]] [[2 x i32] zeroinitializer, [2 x i32] [i32 1, i32 2]]")
        ca = mod.globals["g"].initializer
        @test ca isa ConstantArray
        @test [convert(Int, x) for row in ca.elements for x in row.elements] == [0, 0, 1, 2]
        dispose(mod)
    end

    end

    @testset "vector aggregate constants" begin

    # elements that aren't simple data
    @dispose mod=LLVM.Module("vectors") begin
        gv = GlobalVariable(mod, LLVM.Int64Type(), "vector_element")
        elems = [const_ptrtoint(gv, LLVM.Int64Type()), ConstantInt(Int64(1))]
        cv = ConstantVector(elems)
        @test cv isa ConstantVector
        @test cv.value_type == LLVM.VectorType(LLVM.Int64Type(), 2)
        @test collect(cv.elements) == elems
    end

    # like `ConstantVector::get`, simple data and zeros give other kinds of constants
    let cv = ConstantVector([ConstantInt(Int32(1)), ConstantInt(Int32(2))])
        @test cv isa ConstantDataVector
        @test cv isa LLVM.ConstantData
        @test [convert(Int, x) for x in cv.elements] == [1, 2]
    end
    @test ConstantVector([ConstantInt(Int32(0)), ConstantInt(Int32(0))]) isa
          ConstantAggregateZero

    @test_throws ArgumentError ConstantVector(Constant[])
    @test_throws ArgumentError ConstantVector([ConstantInt(Int32(1)), ConstantInt(Int64(1))])

    end

    @testset "struct aggregate constants" begin

    # from Julia values
    let
        test_struct = TestStruct(true, -99, 1.5)
        constant_struct = ConstantStruct(test_struct, anonymous=true)
        constant_struct_type = constant_struct.value_type

        @test constant_struct_type isa LLVM.StructType
        @test context(constant_struct) == ctx
        @test !ispacked(constant_struct_type)
        @test !isopaque(constant_struct_type)

        @test collect(constant_struct_type.elements) ==
            [LLVM.Int1Type(), LLVM.Int64Type(), LLVM.HalfType()]

        expected_operands = [
            ConstantInt(LLVM.Int1Type(), Int(true)),
            ConstantInt(LLVM.Int64Type(), -99),
            ConstantFP(LLVM.HalfType(), 1.5)
        ]
        @test collect(constant_struct.operands) == expected_operands
    end
    let
        test_struct = TestStruct(false, 52, -2.5)
        constant_struct = ConstantStruct(test_struct)
        constant_struct_type = constant_struct.value_type

        @test constant_struct_type isa LLVM.StructType

        expected_operands = [
            ConstantInt(LLVM.Int1Type(), Int(false)),
            ConstantInt(LLVM.Int64Type(), 52),
            ConstantFP(LLVM.HalfType(), -2.5)
        ]
        @test collect(constant_struct.operands) == expected_operands

        # re-creating the same type shouldn't fail
        ConstantStruct(TestStruct(true, 42, 0))
        # unless it's a conflicting type
        @test_throws ArgumentError ConstantStruct(AnotherTestStruct(1), "TestStruct")

    end
    let
        test_struct = TestSingleton()
        constant_struct = ConstantStruct(test_struct)
        constant_struct_type = constant_struct.value_type

        @test isempty(constant_struct.operands)
    end
    let
        @test_throws ArgumentError ConstantStruct(1)
    end
    let
        i32 = LLVM.Int32Type()
        u = LLVM.UndefValue(i32)
        p = LLVM.PoisonValue(i32)
        @test ConstantStruct(LLVM.Constant[u]) isa LLVM.UndefValue
        @test ConstantStruct(LLVM.Constant[p]) isa LLVM.PoisonValue
        @test ConstantArray(i32, LLVM.Constant[u]).elements[1] isa LLVM.UndefValue
        @test_throws ArgumentError u.elements
        packed = ConstantStruct(TestStruct(true, 1, 1.0), "PackedTestStruct"; packed=true)
        @test ispacked(packed.value_type)
        @test_throws ArgumentError ConstantStruct(TestStruct(true, 1, 1.0), "PackedTestStruct")
    end

    end


    @testset "array data constants" begin

    let
        vec = Int32[1,2,3,4]
        eltyp = LLVM.Int32Type()
        cda = ConstantDataArray(eltyp, vec)
        @test cda isa ConstantDataArray
        @test cda.value_type == LLVM.ArrayType(eltyp, 4)
        @test collect(cda.elements) == ConstantInt.(vec)
    end

    # like in LLVM, arrays of simple data are constant data: they have no operands, and
    # since LLVM 21 no uses either
    @dispose mod=LLVM.Module("data") begin
        cda = ConstantDataArray(Int32[1, 2])
        @test cda isa LLVM.ConstantDataSequential
        @test cda isa LLVM.ConstantData
        @test isempty(cda.operands)
        gv = GlobalVariable(mod, cda.value_type, "data")
        gv.initializer = cda
        @test isempty(cda.uses) == (LLVM.version() >= v"21")
        @test isempty(collect(cda.users)) == (LLVM.version() >= v"21")
    end
    for vec in (UInt8[], zeros(UInt8, 3), zeros(UInt32, 2))
        c = ConstantDataArray(vec)
        @test c isa ConstantAggregateZero
        @test c == LLVM.Value(c.ref)
    end

    # strings
    let
        str = ConstantDataArray(codeunits("hello\0"))
        @test isstring(str)
        @test String(str) == "hello\0"
        @test !isstring(ConstantDataArray(Int32[1, 2]))
        @test_throws ArgumentError String(ConstantDataArray(Int32[1, 2]))
        @test !isstring(ConstantInt(Int8(1)))
    end

    # from Julia values
    for T in [Int8, Int16, Int32, Int64]
        vec = T[1,2,3,4]
        cda = ConstantDataArray(vec)
        @test cda isa ConstantDataArray
        @test length(cda.elements) == length(vec)
        @test collect(cda.elements) == ConstantInt.(vec)
    end
    for T in [Float32, Float64, BFloat16]
        vec = if T == BFloat16
            # LLVM 16 cannot select the vectorized integer conversion that `T[1,2,3,4]`
            # compiles to on hosts with AVX512BF16 (JuliaMath/BFloat16s.jl#107)
            reinterpret(BFloat16, UInt16[0x3f80, 0x4000, 0x4040, 0x4080])
        else
            T[1,2,3,4]
        end
        cda = ConstantDataArray(vec)
        @test cda isa ConstantDataArray
        @test length(cda.elements) == length(vec)
        @test collect(cda.elements) == ConstantFP.(vec)
    end

    # from vectors that aren't stored contiguously
    for vec in [Int32(1):Int32(3), view(Int32[1,0,2,0,3], 1:2:5),
                reinterpret(Int32, Int64[1, 2])]
        cda = ConstantDataArray(vec)
        @test length(cda.elements) == length(vec)
        @test collect(cda.elements) == ConstantInt.(vec)
    end

    # unsupported element types
    @test_throws ArgumentError ConstantDataArray([true, false])
    @test_throws ArgumentError ConstantDataArray(LLVM.IntType(24), Int32[1, 2])
    @test_throws ArgumentError ConstantDataArray(LLVM.Int16Type(), Int32[1, 2])
    @test_throws ArgumentError ConstantDataArray(LLVM.FP128Type(), Float64[1, 2])
    @test_throws ArgumentError ConstantDataArray(LLVM.Int16Type(), Union{Int8,Int16}[Int8(-1)])

    end
end

@dispose ctx=Context(; opaque_pointers=true) mod=LLVM.Module("aggregate_elements") begin
    @testset "aggregate elements" begin

    i32 = LLVM.Int32Type()
    i64 = LLVM.Int64Type()
    elt(c, i) = aggregate_element(c, i)

    # aggregates, with 0-based indices
    let ca = ConstantArray([1, 2])
        @test elt(ca, 0) == ConstantInt(1)
        @test elt(ca, 1) == ConstantInt(2)
        @test elt(ca, 2) === nothing
        @test elt(ca, -1) === nothing
        @test elt(ca, typemax(Int)) === nothing
    end
    let cs = ConstantStruct([ConstantInt(Int8(1)), ConstantInt(Int64(2))])
        @test elt(cs, 1) == ConstantInt(Int64(2))
        @test elt(ConstantArray(cs.value_type, [cs]), 0) == cs
    end
    let cv = ConstantVector([ConstantInt(Int32(1)), ConstantInt(Int32(2))])
        @test cv isa ConstantDataVector
        @test elt(cv, 1) == ConstantInt(Int32(2))
        @test elt(cv, 2) === nothing
    end
    let z = null(LLVM.StructType([i32, i64]))
        @test z isa ConstantAggregateZero
        @test elt(z, 1) == ConstantInt(Int64(0))
        @test elt(z, 2) === nothing
    end

    # undef and poison of a fixed size have elements too
    let u = UndefValue(LLVM.VectorType(i32, 2)), p = PoisonValue(LLVM.ArrayType(i32, 2))
        @test elt(u, 1) == UndefValue(i32)
        @test elt(p, 1) == PoisonValue(i32)
        @test elt(p, 2) === nothing
        @test collect(u.elements) == [UndefValue(i32), UndefValue(i32)]
    end

    # constant expressions don't, even if they have an aggregate type
    let gv = GlobalVariable(mod, i64, "gv")
        ce = const_bitcast(const_ptrtoint(gv, i64), LLVM.VectorType(i32, 2))
        @test ce isa LLVM.ConstantExpr
        @test elt(ce, 0) === nothing
        @test !hasproperty(ce, :elements)
    end

    # scalars have neither
    @test_throws "is not an aggregate or vector type" elt(ConstantInt(Int32(1)), 0)
    @test_throws "is not an aggregate or vector type" ConstantInt(Int32(1)).elements
    @test_throws "is not an aggregate or vector type" UndefValue(i32).elements

    # vector splats of simple values are known up to the minimum length of a scalable
    # vector, but a scalable vector doesn't have a known number of elements
    let typ = LLVM.ScalableVectorType(i64, 2)
        z = null(typ)
        @test elt(z, 0) == ConstantInt(Int64(0))
        @test elt(z, 1) == ConstantInt(Int64(0))
        @test elt(z, 2) === nothing
        @test_throws "number of elements of a scalable vector is not known" z.elements
        for c in (UndefValue(typ), PoisonValue(typ))
            @test elt(c, 0) === nothing
            @test_throws "is not known" c.elements
        end
    end

    # since LLVM 23, splats of floating-point values and null pointers are single constants,
    # but they have the same elements
    let typ = LLVM.VectorType(LLVM.FloatType(), 2)
        z = null(typ)
        @test z isa (LLVM.version() >= v"23" ? ConstantFP : ConstantAggregateZero)
        @test collect(z.elements) == [ConstantFP(0f0), ConstantFP(0f0)]
        @test elt(z, 1) == ConstantFP(0f0)
        @test elt(z, 2) === nothing
    end
    let ptr = LLVM.PointerType(), typ = LLVM.VectorType(ptr, 2)
        z = null(typ)
        @test z isa (LLVM.version() >= v"23" ? PointerNull : ConstantAggregateZero)
        @test collect(z.elements) == [null(ptr), null(ptr)]
        @test elt(z, 1) == null(ptr)
    end
    let typ = LLVM.ScalableVectorType(LLVM.FloatType(), 2)
        z = null(typ)
        @test elt(z, 1) == ConstantFP(0f0)
        @test elt(z, 2) === nothing
        @test_throws "is not known" z.elements
    end

    end
end

# since LLVM 20, vector splats of integers and floating-point values can be single constants
# (by default since LLVM 23 for floating-point values), which only global options enable.
# they are set in the process instead of through JULIA_LLVM_ARGS, which Julia's own LLVM
# also parses, and rejects when it is older than the library under test.
if LLVM.version() >= v"20"
@testset "aggregate elements of splats" begin
    opts = ["-use-constant-int-for-fixed-length-splat",
            "-use-constant-int-for-scalable-splat"]
    LLVM.version() < v"23" && push!(opts, "-use-constant-fp-for-fixed-length-splat")
    (; out, err, success) = execute_code("""
        LLVM.clopts($(join(repr.(opts), ", ")))
        @dispose ctx=Context() begin
            for c in (const_splat(LLVM.VectorType(LLVM.Int64Type(), 2), 3),
                      const_splat(LLVM.VectorType(LLVM.FloatType(), 2), 3.0))
                println(nameof(typeof(c)), " ", join(string.(c.elements), ", "), " ",
                        string(aggregate_element(c, 1)), " ", aggregate_element(c, 2))
            end
            mod = parse(LLVM.Module, \"\"\"
                define <vscale x 2 x i64> @f() {
                  ret <vscale x 2 x i64> splat (i64 3)
                }\"\"\")
            c = only(collect(only(mod.functions).blocks)[1].instructions).operands[1]
            dispose(mod)
            println(nameof(typeof(c)), " ", string(aggregate_element(c, 1)), " ",
                    aggregate_element(c, 2))
            try
                c.elements
            catch err
                println(err)
            end
        end""")
    @test success
    lines = split(out, '\n')
    @test lines[1] == "ConstantInt i64 3, i64 3 i64 3 nothing"
    @test lines[2] == "ConstantFP float 3.000000e+00, float 3.000000e+00 float 3.000000e+00 nothing"
    @test lines[3] == "ConstantInt i64 3 nothing"
    @test occursin("is not known", lines[4])
    success || println(err)
end
end

# constant expressions
@dispose ctx=Context() begin
    @testset "constant expressions" begin

    # inline assembly
    if supports_typed_pointers(ctx)
        let
            ft = LLVM.FunctionType(LLVM.VoidType())
            asm = InlineAsm(ft, "nop", "", false)
            @check_ir asm "void ()* asm \"nop\", \"\""
        end
    else
        let
            ft = LLVM.FunctionType(LLVM.VoidType())
            asm = InlineAsm(ft, "nop", "", false)
            @check_ir asm "ptr asm \"nop\", \"\""
        end
    end

    # integer
    let
        val = LLVM.ConstantInt(Int32(42))

        for f = [const_neg, const_nswneg]
            ce = f(val)::LLVM.Constant
            @check_ir ce "i32 -42"
        end

        ce = const_not(val)::LLVM.Constant
        @check_ir ce "i32 -43"

        other_val = LLVM.ConstantInt(Int32(2))

        for f in [const_add, const_nswadd, const_nuwadd]
            ce = f(val, other_val)::LLVM.Constant
            @check_ir ce "i32 44"
        end

        for f in [const_sub, const_nswsub, const_nuwsub]
            ce = f(val, other_val)::LLVM.Constant
            @check_ir ce "i32 40"
        end

        if LLVM.version() < v"21"
            for f in [const_mul, const_nswmul, const_nuwmul]
                ce = f(val, other_val)::LLVM.Constant
                @check_ir ce "i32 84"
            end
        end

        ce = const_xor(val, other_val)::LLVM.Constant
        @check_ir ce "i32 40"

        if LLVM.version() < v"19"
            ce = const_icmp(LLVM.API.LLVMIntUGT, val, other_val)::LLVM.Constant
            @check_ir ce "i1 true"

            ce = const_shl(val, other_val)::LLVM.Constant
            @check_ir ce "i32 168"
        end

        for f in [const_trunc, const_truncorbitcast]
            ce = const_trunc(val, LLVM.Int16Type())::LLVM.Constant
            @check_ir ce "i16 42"
        end

        ce = const_bitcast(val, LLVM.FloatType())::LLVM.Constant
        @check_ir ce (LLVM.version() >= v"23" ? "float 5.885450e-44" : "float 0x36F5000000000000")

        if LLVM.version() < v"18"
            ce = const_and(val, other_val)::LLVM.Constant
            @check_ir ce "i32 2"

            ce = const_or(val, other_val)::LLVM.Constant
            @check_ir ce "i32 42"

            for f in [const_uitofp, const_sitofp]
                ce = f(val, LLVM.FloatType())::LLVM.Constant
                @check_ir ce "float 4.200000e+01"
            end

            for f in [const_sext, const_zext]
                ce = f(val, LLVM.Int64Type())::LLVM.Constant
                @check_ir ce "i64 42"
            end

            for f in [const_lshr, const_ashr]
                ce = f(val, other_val)::LLVM.Constant
                @check_ir ce "i32 10"
            end

            for f in [const_sextorbitcast, const_zextorbitcast]
                ce = f(val, LLVM.Int64Type())::LLVM.Constant
                @check_ir ce "i64 42"
            end

            ce = const_intcast(val, LLVM.Int64Type(), true)::LLVM.Constant
            @check_ir ce "i64 42"

            ce = const_intcast(val, LLVM.Int16Type(), true)::LLVM.Constant
            @check_ir ce "i16 42"
        end
    end

    # floating-point
    let
        val = LLVM.ConstantFP(Float32(42.); )

        other_val = LLVM.ConstantFP(Float32(2.))
        if LLVM.version() < v"19"
            ce = const_fcmp(LLVM.API.LLVMRealUGT, val, other_val)::LLVM.Constant
            @check_ir ce "i1 true"
        end

        if LLVM.version() < v"18"
            for f in [const_fptoui, const_fptosi]
                ce = const_fptoui(val, LLVM.Int32Type())::LLVM.Constant
                @check_ir ce "i32 42"
            end

            for f in [const_fptrunc, const_fpcast]
                ce = f(val, LLVM.HalfType())::LLVM.Constant
                @check_ir ce "half 0xH5140"
            end

            for f in [const_fpext, const_fpcast]
                ce = f(val, LLVM.DoubleType())::LLVM.Constant
                @check_ir ce "double 4.200000e+01"
            end
        end
    end

    # pointer
    let
        ptr = LLVM.PointerNull(LLVM.PointerType(LLVM.Int32Type()))

        ce = const_ptrtoint(ptr, LLVM.Int32Type())::LLVM.Constant
        @check_ir ce "i32 0"

        ce = const_inttoptr(ce, ptr.value_type)::LLVM.Constant
        if supports_typed_pointers(ctx)
            @check_ir ce "i32* null"
        else
            @check_ir ce "ptr null"
        end
        @test isempty(ptr.uses)
        for f in [const_addrspacecast, const_pointercast]
            ce = f(ptr, LLVM.PointerType(LLVM.Int32Type(), 1))::LLVM.Constant
            if supports_typed_pointers(ctx)
                @check_ir ce "i32 addrspace(1)* addrspacecast (i32* null to i32 addrspace(1)*)"
            else
                @check_ir ce "ptr addrspace(1) addrspacecast (ptr null to ptr addrspace(1))"
            end
            # deletion of a constant
            if LLVM.version() < v"21"
                @test !isempty(ptr.uses)
            else
                # LLVM 21+ removed uselist from constants
                @test isempty(ptr.uses)
            end
            LLVM.unsafe_destroy!(ce)
            @test isempty(ptr.uses)
        end
    end

    # gep, inbounds_gep, select, extractelement, insertelement, shufflevector, exactvalue, insertvalue

    # splats
    let
        T = LLVM.VectorType(LLVM.FloatType(), 4)
        one = ConstantFP(LLVM.FloatType(), 1)
        c = const_splat(T, one)::LLVM.Constant
        @test c.value_type == T
        @test occursin("float 1.000000e+00", string(c))
        zero = const_splat(T, ConstantFP(LLVM.FloatType(), 0))
        @test zero isa (LLVM.version() >= v"23" ? ConstantFP : ConstantAggregateZero)
        @test isnull(zero)
        @test zero.value_type == T
        @test_throws "Cannot splat a value of type i32" const_splat(T, ConstantInt(Int32(1)))

        # from Julia numbers
        @test const_splat(T, 1) == c
        @test const_splat(T, 1.0) == c
        Ti = LLVM.VectorType(LLVM.Int16Type(), 2)
        ci = const_splat(Ti, 3)
        @test ci.value_type == Ti
        @test occursin("i16 3", string(ci))
        @test_throws ArgumentError const_splat(Ti, 1.5)
        # signed values are sign-extended to wider elements
        Tw = LLVM.VectorType(LLVM.IntType(128), 2)
        @test const_splat(Tw, Int64(-1)) == const_splat(Tw, Int128(-1))
        @test occursin("i128 -1", string(const_splat(Tw, Int64(-1))))
        @test occursin("i128 18446744073709551615", string(const_splat(Tw, typemax(UInt64))))
        @test_throws MethodError const_splat(Ti, 1im)
        @dispose other_ctx=Context() begin
            @test_throws "different contexts" const_splat(T, ConstantFP(LLVM.FloatType(), 1))
        end
    end

    # getelementptr
    @dispose mod=LLVM.Module("gep") dl=LLVM.DataLayout("e-i64:64-p1:64:64:64:32") begin
        T_struct = LLVM.StructType([LLVM.Int8Type(), LLVM.Int32Type(), LLVM.Int64Type()])
        gv = GlobalVariable(mod, T_struct, "gv")
        ce = const_gep(T_struct, gv, [ConstantInt(Int32(0)), ConstantInt(Int32(2))])
        @test ce isa ConstantExpr
        @test ce.source_element_type == T_struct
        @test ce.indices == [ConstantInt(Int32(0)), ConstantInt(Int32(2))]
        @test_throws ArgumentError ce.indices[1] = ConstantInt(Int32(1))
        @test LLVM.constant_offset(ce, dl) == 8
        @test LLVM.constant_offset(ce, dl) isa BigInt
        @test LLVM.constant_offset(Int, ce, dl) === 8
        @test LLVM.constant_offset(Int8, ce, dl) === Int8(8)

        gv8 = GlobalVariable(mod, LLVM.Int8Type(), "gv8")
        ce = const_inbounds_gep(LLVM.Int8Type(), gv8, [ConstantInt(Int64(-4))])
        @test ce.source_element_type == LLVM.Int8Type()
        @test LLVM.constant_offset(ce, dl) == -4
        @test_throws InexactError LLVM.constant_offset(UInt, ce, dl)

        # no-wrap flags (on an out-of-bounds index, which LLVM can't infer them for)
        idx = [ConstantInt(Int64(2))]
        @test !const_gep(LLVM.Int8Type(), gv8, idx).inbounds
        @test ce.inbounds
        let ce = const_gep(LLVM.Int8Type(), gv8, idx; inbounds=true)
            @test ce.inbounds
            @check_ir ce "getelementptr inbounds (i8, "
        end
        if LLVM.version() >= v"19"
            @test ce.nusw && !ce.nuw
            plain = const_gep(LLVM.Int8Type(), gv8, idx)
            @test !plain.nusw && !plain.nuw
            ce = const_gep(LLVM.Int8Type(), gv8, idx; nusw=true, nuw=true)
            @test !ce.inbounds && ce.nusw && ce.nuw
            @check_ir ce "getelementptr nusw nuw (i8, "
            ce = const_gep(LLVM.Int8Type(), gv8, idx; inbounds=true, nuw=true)
            @test ce.inbounds && ce.nusw && ce.nuw
            @check_ir ce "getelementptr inbounds nuw (i8, "
        else
            @test !hasproperty(ce, :nusw)
            @test_throws ArgumentError const_gep(LLVM.Int8Type(), gv8, idx; nuw=true)
        end

        # the index width of the address space determines the width of the offset
        gv1 = GlobalVariable(mod, LLVM.Int8Type(), "gv1", 1)
        ce = const_gep(LLVM.Int8Type(), gv1, [ConstantInt(Int64(2)^32 - 1)])
        @test LLVM.constant_offset(ce, dl) == -1

        ce = const_ptrtoint(gv, LLVM.Int64Type())
        @test ce isa ConstantExpr
        @test_throws ArgumentError ce.source_element_type
        @test_throws ArgumentError ce.indices
        @test_throws ArgumentError ce.inbounds
        LLVM.version() >= v"19" && @test_throws ArgumentError ce.nuw
        @test_throws ArgumentError LLVM.constant_offset(ce, dl)

        # instructions
        ft = LLVM.FunctionType(LLVM.VoidType(), [LLVM.PointerType(T_struct),
                                                 LLVM.PointerType(LLVM.Int8Type()),
                                                 LLVM.Int64Type()])
        fn = LLVM.Function(mod, "f", ft)
        p_struct, p_i8, idx = fn.parameters
        @dispose builder=IRBuilder() begin
            position!(builder, LLVM.at_end(BasicBlock(fn, "entry")))
            inst = gep!(builder, T_struct, p_struct,
                        [ConstantInt(Int64(1)), ConstantInt(Int32(1))])
            @test inst isa LLVM.GetElementPtrInst
            @test LLVM.constant_offset(inst, dl) == 16 + 4
            inst = gep!(builder, LLVM.Int8Type(), p_i8, [idx])
            @test LLVM.constant_offset(inst, dl) === nothing
            @test LLVM.constant_offset(Int, inst, dl) === nothing

            # vectors of pointers
            T_vec = LLVM.VectorType(LLVM.Int64Type(), 2)
            inst = gep!(builder, LLVM.Int8Type(), p_i8, [null(T_vec)])
            @test inst.value_type isa LLVM.VectorType
            @test_throws ArgumentError LLVM.constant_offset(inst, dl)
            ret!(builder)
        end
    end

    end
end

# rebuilding constant expressions
@dispose ctx=Context(; opaque_pointers=true) mod=LLVM.Module("SomeModule") begin
    T_ptr10 = LLVM.PointerType(10)
    gv = GlobalVariable(mod, LLVM.Int64Type(), "gv")
    gv10 = GlobalVariable(mod, LLVM.Int64Type(), "gv10", 10)

    ce = const_ptrtoint(gv, LLVM.Int64Type())
    new = with_operands(ce, [gv10])
    @test new isa ConstantExpr
    @test new.opcode == LLVM.Opcode.PtrToInt
    @test new.operands[1] == gv10
    @test new.value_type == LLVM.Int64Type()

    # with another type
    ce = const_addrspacecast(gv, T_ptr10)
    new = with_operands(ce, [gv10]; type=LLVM.PointerType())
    @test new.opcode == LLVM.Opcode.AddrSpaceCast
    @test new.value_type == LLVM.PointerType()

    # getelementptr, with another source element type
    ce = const_inbounds_gep(LLVM.Int64Type(), gv, [ConstantInt(Int64(1))])
    new = with_operands(ce, [gv10, ConstantInt(Int64(2))]; type=T_ptr10)
    @test new.source_element_type == LLVM.Int64Type()
    @test new.operands[1] == gv10
    @test new.value_type == T_ptr10
    new = with_operands(ce, [gv, ConstantInt(Int64(2))]; source_type=LLVM.Int32Type())
    @test new.source_element_type == LLVM.Int32Type()

    @test_throws ArgumentError with_operands(ce, [gv])
end

# constant expressions as instructions
@dispose ctx=Context(; opaque_pointers=true) mod=parse(LLVM.Module, """
        @gv = global [4 x i64] zeroinitializer
        define i64 @f() {
          %v = load i64, ptr getelementptr inbounds ([4 x i64], ptr @gv, i64 0, i64 2)
          ret i64 %v
        }""") begin
    f = mod.functions["f"]
    load = first(f.entry.instructions)
    ce = load.operands[1]
    @test ce isa ConstantExpr
    inst = Instruction(LLVM.before(load), ce, "addr")
    @test inst isa LLVM.GetElementPtrInst
    @test inst.parent == f.entry
    @test inst.name == "addr"
    @test collect(inst.operands) == collect(ce.operands)
    @test inst.source_element_type == ce.source_element_type
    @test first(f.entry.instructions) == inst
    # the constant expression is left alone
    @test load.operands[1] == ce
    load.operands[1] = inst
    @test verify(mod) === nothing
    @check_ir inst "getelementptr inbounds [4 x i64], ptr @gv, i64 0, i64 2"

    let ce = const_ptrtoint(mod.globals["gv"], LLVM.Int64Type())
        inst = Instruction(LLVM.before(f.entry.terminator), ce)
        @test inst isa LLVM.PtrToIntInst
        @test isempty(inst.name)
        @test inst.operands[1] == mod.globals["gv"]
    end

    # a detached instruction, inserted later
    let ce = const_ptrtoint(mod.globals["gv"], LLVM.Int32Type())
        inst = Instruction(ce)
        @test inst isa LLVM.PtrToIntInst
        @test inst.parent === nothing
        @test LLVM.value_type(inst) == LLVM.Int32Type()
        move!(inst, LLVM.before(f.entry.terminator))
        @test inst.parent == f.entry
        detached = Instruction(ce)
        erase!(detached)
    end

    # an instruction can't be inserted after the terminator
    @test_throws ArgumentError Instruction(LLVM.at_end(f.entry), ce)
    @test verify(mod) === nothing
end

# other constants
@dispose ctx=Context() begin
    @testset "other constants" begin

    ptr = supports_typed_pointers(ctx) ? "i8*" : "ptr"

    # block addresses
    @dispose mod=parse(LLVM.Module, """
        define void @f(i1 %c) {
        entry:
          br i1 %c, label %a, label %b
        a:
          indirectbr $ptr blockaddress(@f, %b), [label %b]
        b:
          ret void
        }""") begin
        f = mod.functions["f"]
        entry, a, b = f.blocks
        ba = a.terminator.operands[1]
        @test ba isa BlockAddress
        @test ba.function == f
        @test ba.block == b
        @test BlockAddress(b) == ba
        @test b.address_taken
        @test !a.address_taken && !entry.address_taken
        @check_ir BlockAddress(a) "blockaddress(@f, %a)"
        @test all(op -> op isa Value, ba.operands)
        let detached = BasicBlock("detached")
            @test_throws ArgumentError BlockAddress(detached)
            erase!(detached)
        end
    end

    # the `none` token
    let none = null(LLVM.TokenType())
        @test none isa ConstantTokenNone
        @check_ir none "none"
    end
    pers = supports_typed_pointers(ctx) ? "i32 (...)*" : "ptr"
    @dispose mod=parse(LLVM.Module, """
        declare void @g()
        declare i32 @__CxxFrameHandler3(...)
        define void @f() personality $pers @__CxxFrameHandler3 {
        entry:
          invoke void @g() to label %exit unwind label %cleanup
        cleanup:
          %cp = cleanuppad within none []
          cleanupret from %cp unwind to caller
        exit:
          ret void
        }""") begin
        cp = first(mod.functions["f"].blocks[2].instructions)
        @test only(cp.operands) isa ConstantTokenNone
    end

    # the zero value of target extension types
    if LLVM.version() >= v"16"
        @dispose mod=parse(LLVM.Module,
                           "@g = global target(\"spirv.Event\") zeroinitializer") begin
            @test mod.globals["g"].initializer isa ConstantTargetNone
        end
    end

    # signed pointers
    if LLVM.version() >= v"19"
        @dispose mod=parse(LLVM.Module, """
            define void @f() {
              ret void
            }
            @g = global ptr ptrauth (ptr @f, i32 0)""") begin
            init = mod.globals["g"].initializer
            @test init isa ConstantPtrAuth
            @test first(init.operands) == mod.functions["f"]
        end
    end

    # references to global values, which the C API reports as instructions
    @dispose ctx=Context(; opaque_pointers=true) mod=parse(LLVM.Module, """
        declare void @f()
        @dso = global ptr dso_local_equivalent @f
        @nocfi = global ptr no_cfi @f""") begin
        f = mod.functions["f"]
        dso = mod.globals["dso"].initializer
        @test dso isa DSOLocalEquivalent
        @test dso.global_value == f
        @test DSOLocalEquivalent(f) == dso
        @test string(dso) == "ptr dso_local_equivalent @f"
        nocfi = mod.globals["nocfi"].initializer
        @test nocfi isa NoCFIValue
        @test nocfi.global_value == f
        @test NoCFIValue(f) == nocfi
        @test string(nocfi) == "ptr no_cfi @f"
        @test first(f.uses).user isa Union{DSOLocalEquivalent,NoCFIValue}
    end

    # every kind of value that can be reached through the C API has a wrapper type, so
    # that LLVM.jl doesn't throw when it encounters one (the MemorySSA kinds can't)
    memoryssa = (LLVM.API.LLVMMemoryUseValueKind, LLVM.API.LLVMMemoryDefValueKind,
                 LLVM.API.LLVMMemoryPhiValueKind)
    unregistered = [kind for kind in instances(LLVM.API.LLVMValueKind)
                    if LLVM.isavailable(kind) && !(kind in memoryssa) &&
                       LLVM.value_kinds[Int(kind)+1] === Nothing]
    @test isempty(unregistered)

    end
end

# convert_users_to_instructions!
if LLVM.version() >= v"17"
@testset "convert users to instructions" begin

# a global used through a constant-expression GEP inside a function
@dispose ctx=Context() builder=IRBuilder() mod=LLVM.Module("SomeModule") begin
    T_i32 = LLVM.Int32Type()
    T_arr = LLVM.ArrayType(T_i32, 4)
    gv = GlobalVariable(mod, T_arr, "gv")

    fn = LLVM.Function(mod, "f", LLVM.FunctionType(T_i32, LLVM.LLVMType[]))
    position!(builder, LLVM.at_end(BasicBlock(fn, "entry")))
    ce = const_gep(T_arr, gv, LLVM.Constant[ConstantInt(Int32(0)), ConstantInt(Int32(2))])
    loadinst = load!(builder, T_i32, ce)
    ret!(builder, loadinst)

    # before: the load's pointer operand is a constant expression
    @test loadinst.operands[1] isa LLVM.ConstantExpr

    @test convert_users_to_instructions!(LLVM.Constant[gv])

    # after: the operand is an instruction, and the dead constexpr is gone
    @test loadinst.operands[1] isa LLVM.Instruction
    @check_ir loadinst.operands[1] "getelementptr"
    @test all(u -> u.user isa LLVM.Instruction, gv.uses)

    # calling again is a no-op
    @test !convert_users_to_instructions!(LLVM.Constant[gv])
end

# a global used directly (no constant expression): a no-op
@dispose ctx=Context() builder=IRBuilder() mod=LLVM.Module("SomeModule") begin
    T_i32 = LLVM.Int32Type()
    gv = GlobalVariable(mod, T_i32, "gv")

    fn = LLVM.Function(mod, "f", LLVM.FunctionType(T_i32, LLVM.LLVMType[]))
    position!(builder, LLVM.at_end(BasicBlock(fn, "entry")))
    ret!(builder, load!(builder, T_i32, gv))

    @test !convert_users_to_instructions!(LLVM.Constant[gv])
end

# a phi whose incoming value is a constant expression: the materialized
# instruction lands in the incoming block, not in the phi's block
@dispose ctx=Context() builder=IRBuilder() mod=LLVM.Module("SomeModule") begin
    T_i32 = LLVM.Int32Type()
    T_ptr = LLVM.PointerType(T_i32)
    T_arr = LLVM.ArrayType(T_i32, 4)
    gv = GlobalVariable(mod, T_arr, "gv")

    fn = LLVM.Function(mod, "f", LLVM.FunctionType(T_i32, [LLVM.Int1Type()]))
    entry = BasicBlock(fn, "entry")
    left = BasicBlock(fn, "left")
    merge = BasicBlock(fn, "merge")

    position!(builder, LLVM.at_end(entry))
    br!(builder, fn.parameters[1], left, merge)
    position!(builder, LLVM.at_end(left))
    br!(builder, merge)
    position!(builder, LLVM.at_end(merge))
    ce = const_gep(T_arr, gv, LLVM.Constant[ConstantInt(Int32(0)), ConstantInt(Int32(2))])
    phi = phi!(builder, T_ptr)
    append!(phi.incoming, [(ce, left), (null(T_ptr), entry)])
    append!(phi.incoming, phi.incoming)
    @test length(phi.incoming) == 4
    ret!(builder, load!(builder, T_i32, phi))

    @test convert_users_to_instructions!(LLVM.Constant[gv])

    hasgep(bb) = any(inst -> occursin("getelementptr", string(inst)), bb.instructions)
    @test hasgep(left)    # materialized in the incoming block
    @test !hasgep(merge)  # not in the phi's own block
end

# options that require LLVM 19+
if LLVM.version() >= v"19"

# `func` restricts the rewrite to a single function
@dispose ctx=Context() builder=IRBuilder() mod=LLVM.Module("SomeModule") begin
    T_i32 = LLVM.Int32Type()
    T_arr = LLVM.ArrayType(T_i32, 4)
    gv = GlobalVariable(mod, T_arr, "gv")
    ft = LLVM.FunctionType(T_i32, LLVM.LLVMType[])
    idxs = LLVM.Constant[ConstantInt(Int32(0)), ConstantInt(Int32(2))]

    f1 = LLVM.Function(mod, "f1", ft)
    position!(builder, LLVM.at_end(BasicBlock(f1, "entry")))
    l1 = load!(builder, T_i32, const_gep(T_arr, gv, idxs))
    ret!(builder, l1)

    f2 = LLVM.Function(mod, "f2", ft)
    position!(builder, LLVM.at_end(BasicBlock(f2, "entry")))
    l2 = load!(builder, T_i32, const_gep(T_arr, gv, idxs))
    ret!(builder, l2)

    # (both loads share the same uniqued constant expression)
    @test convert_users_to_instructions!(LLVM.Constant[gv]; func=f1)
    @test l1.operands[1] isa LLVM.Instruction   # rewritten in f1
    @test l2.operands[1] isa LLVM.ConstantExpr   # untouched in f2
end

# `include_self` also converts the passed constants themselves
@dispose ctx=Context() builder=IRBuilder() mod=LLVM.Module("SomeModule") begin
    T_i32 = LLVM.Int32Type()
    T_arr = LLVM.ArrayType(T_i32, 4)
    gv = GlobalVariable(mod, T_arr, "gv")

    fn = LLVM.Function(mod, "f", LLVM.FunctionType(T_i32, LLVM.LLVMType[]))
    position!(builder, LLVM.at_end(BasicBlock(fn, "entry")))
    ce = const_gep(T_arr, gv, LLVM.Constant[ConstantInt(Int32(0)), ConstantInt(Int32(1))])
    loadinst = load!(builder, T_i32, ce)
    ret!(builder, loadinst)

    # without include_self, only (constant) users of `ce` are considered: none
    @test !convert_users_to_instructions!(LLVM.Constant[ce]; include_self=false)
    @test loadinst.operands[1] isa LLVM.ConstantExpr

    # with include_self, the constant expression itself is materialized
    @test convert_users_to_instructions!(LLVM.Constant[ce]; include_self=true)
    @test loadinst.operands[1] isa LLVM.Instruction
end

# `remove_dead_constants=false` keeps the now-dead constant expression around
@dispose ctx=Context() builder=IRBuilder() mod=LLVM.Module("SomeModule") begin
    T_i32 = LLVM.Int32Type()
    T_arr = LLVM.ArrayType(T_i32, 4)
    gv = GlobalVariable(mod, T_arr, "gv")

    fn = LLVM.Function(mod, "f", LLVM.FunctionType(T_i32, LLVM.LLVMType[]))
    position!(builder, LLVM.at_end(BasicBlock(fn, "entry")))
    ce = const_gep(T_arr, gv, LLVM.Constant[ConstantInt(Int32(0)), ConstantInt(Int32(2))])
    ret!(builder, load!(builder, T_i32, ce))

    @test convert_users_to_instructions!(LLVM.Constant[gv]; remove_dead_constants=false)
    # the dead constant expression is retained as a user of `gv`
    @test any(u -> u.user isa LLVM.ConstantExpr, gv.uses)
end

else

# the extra options are rejected before LLVM 19
@dispose ctx=Context() mod=LLVM.Module("SomeModule") begin
    gv = GlobalVariable(mod, LLVM.Int32Type(), "gv")
    @test_throws ArgumentError convert_users_to_instructions!(LLVM.Constant[gv]; include_self=true)
    @test_throws ArgumentError convert_users_to_instructions!(LLVM.Constant[gv]; func=nothing, remove_dead_constants=false)
end

end

end
end

# interposable definitions
@dispose ctx=Context() mod=parse(LLVM.Module, """
    define void @external() { ret void }
    define weak void @weak() { ret void }
    define linkonce void @linkonce() { ret void }
    define linkonce_odr void @linkonce_odr() { ret void }
    define internal void @internal() { ret void }
    """) begin
    @test !isinterposable(mod.functions["external"])
    @test isinterposable(mod.functions["weak"])
    @test isinterposable(mod.functions["linkonce"])
    @test !isinterposable(mod.functions["linkonce_odr"])
    @test !isinterposable(mod.functions["internal"])
end
@dispose ctx=Context() mod=parse(LLVM.Module, """
    @gv = global i32 0
    define void @external() { ret void }
    define dso_local void @local() { ret void }

    !llvm.module.flags = !{!0}
    !0 = !{i32 1, !"SemanticInterposition", i32 1}
    """) begin
    # with semantic interposition, definitions that aren't dso_local can be replaced
    @test isinterposable(mod.functions["external"])
    @test !isinterposable(mod.functions["local"])
    @test isinterposable(mod.globals["gv"])
end

# global values
@dispose ctx=Context() mod=LLVM.Module("SomeModule") begin
    st = LLVM.StructType("SomeType")
    # LLVM 21 disallows opaque types as SSA values, so give the struct a body.
    elements!(st, [LLVM.Int32Type()])
    ft = LLVM.FunctionType(st, [st])
    fn = LLVM.Function(mod, "SomeFunction", ft)

    @test isdeclaration(fn)
    @test fn.linkage == LLVM.API.LLVMExternalLinkage
    fn.linkage = LLVM.API.LLVMAvailableExternallyLinkage
    @test fn.linkage == LLVM.API.LLVMAvailableExternallyLinkage

    @test fn.section == ""
    fn.section = "SomeSection"
    @test fn.section == "SomeSection"

    @test fn.visibility == LLVM.API.LLVMDefaultVisibility
    fn.visibility = LLVM.API.LLVMHiddenVisibility
    @test fn.visibility == LLVM.API.LLVMHiddenVisibility

    @test fn.dllstorage == LLVM.API.LLVMDefaultStorageClass
    fn.dllstorage = LLVM.API.LLVMDLLImportStorageClass
    @test fn.dllstorage == LLVM.API.LLVMDLLImportStorageClass

    @test fn.unnamed_addr == LLVM.API.LLVMNoUnnamedAddr
    fn.unnamed_addr = LLVM.API.LLVMGlobalUnnamedAddr
    @test fn.unnamed_addr == LLVM.API.LLVMGlobalUnnamedAddr
    @check_ir fn " unnamed_addr"
    fn.unnamed_addr = LLVM.API.LLVMLocalUnnamedAddr
    @test fn.unnamed_addr == LLVM.API.LLVMLocalUnnamedAddr
    @check_ir fn " local_unnamed_addr"
    fn.unnamed_addr = LLVM.API.LLVMNoUnnamedAddr
    @test fn.unnamed_addr == LLVM.API.LLVMNoUnnamedAddr
    @test_throws MethodError fn.unnamed_addr = true

    # hidden visibility implies dso_local
    @test fn.dso_local
    let gv = GlobalVariable(mod, LLVM.Int32Type(), "SomeDSOLocalGlobal")
        @test !gv.dso_local
        gv.dso_local = true
        @test gv.dso_local
        @check_ir gv "external dso_local global"
        gv.dso_local = false
        @test !gv.dso_local
        @test !occursin("dso_local", string(gv))
        erase!(gv)
    end

    str = MDString("bar")
    md = MDNode([str])
    @test isempty(fn.metadata)
    @test !haskey(fn.metadata, "foo")
    @test_throws KeyError fn.metadata["foo"]
    fn.metadata["foo"] = md
    @test !isempty(fn.metadata)
    @test haskey(fn.metadata, "foo")
    @test fn.metadata["foo"] == md
    @test collect(values(fn.metadata)) == [md]
    delete!(fn.metadata, "foo")
    @test isempty(fn.metadata)
    fn.metadata["foo"] = md
    @test !isempty(fn.metadata)
    empty!(fn.metadata)
    @test isempty(fn.metadata)
end

# global variables
@dispose ctx=Context() mod=LLVM.Module("SomeModule") begin
    @test isempty(mod.globals)
    gv = GlobalVariable(mod, LLVM.Int32Type(), "SomeGlobal")
    @test !isempty(mod.globals)

    show(devnull, gv)

    @test gv.initializer === nothing
    init = ConstantInt(Int32(0))
    gv.initializer = init
    @test gv.initializer == init
    gv.initializer = nothing
    @test gv.initializer === nothing

    # `threadlocal` is a Bool view of `threadlocal_mode`
    @test !gv.threadlocal
    @test gv.threadlocal_mode == LLVM.API.LLVMNotThreadLocal
    gv.threadlocal = true
    @test gv.threadlocal
    @test gv.threadlocal_mode == LLVM.API.LLVMGeneralDynamicTLSModel
    @check_ir gv "thread_local global"
    gv.threadlocal_mode = LLVM.API.LLVMLocalExecTLSModel
    @test gv.threadlocal
    @check_ir gv "thread_local(localexec) global"
    gv.threadlocal = true       # doesn't replace a more specific model
    @test gv.threadlocal_mode == LLVM.API.LLVMLocalExecTLSModel
    gv.threadlocal = false
    @test !gv.threadlocal
    @test gv.threadlocal_mode == LLVM.API.LLVMNotThreadLocal
    gv.threadlocal = true

    @test !gv.constant
    gv.constant = true
    @test gv.constant
    @check_ir gv "constant i32"
    gv.constant = false
    @test !gv.constant
    # `isconstant` checks whether a value is a constant, which a global variable is
    @test isconstant(gv)

    @test !gv.externally_initialized
    gv.externally_initialized = true
    @test gv.externally_initialized
    @check_ir gv "externally_initialized global"
    gv.externally_initialized = false
    @test !gv.externally_initialized

    @test gv.alignment == 0
    gv.alignment = 4
    @test gv.alignment == 4
    @test_throws ArgumentError gv.alignment = 3
    gv.alignment = 0
    @test gv.alignment == 0

    @test gv.threadlocal_mode == LLVM.API.LLVMGeneralDynamicTLSModel
    gv.threadlocal_mode = LLVM.API.LLVMNotThreadLocal
    @test gv.threadlocal_mode == LLVM.API.LLVMNotThreadLocal

    # the used lists are sets of global values, stored in a special global variable
    for (set, name) in ((mod.used, "llvm.used"), (mod.compiler_used, "llvm.compiler.used"))
        @test isempty(set)
        @test !haskey(mod.globals, name)
        fn = LLVM.Function(mod, "used_function", LLVM.FunctionType(LLVM.VoidType()))
        @test push!(set, gv) === set
        @test haskey(mod.globals, name)
        @test mod.globals[name].linkage == LLVM.API.LLVMAppendingLinkage
        union!(set, [fn, gv])   # duplicates are ignored
        @test length(set) == 2
        @test collect(set) == [gv, fn]
        @test gv in set && fn in set
        @test delete!(set, gv) === set
        @test collect(set) == [fn]
        @test !(gv in set)
        delete!(set, gv)        # deleting a value that isn't in the set is a no-op
        @test length(set) == 1
        setdiff!(set, [fn])
        @test isempty(set)
        @test !haskey(mod.globals, name)
        push!(set, fn)
        @test empty!(set) === set
        @test isempty(set)
        erase!(fn)
    end

    # both lists are independent
    push!(mod.used, gv)
    @test gv in mod.used && !(gv in mod.compiler_used)
    empty!(mod.used)

    # lists created elsewhere may contain duplicates, which are only reported once
    list = ConstantArray(gv.value_type, [gv, gv])
    used = GlobalVariable(mod, list.value_type, "llvm.used")
    used.initializer = list
    used.linkage = LLVM.API.LLVMAppendingLinkage
    @test length(mod.used) == 1
    @test collect(mod.used) == [gv]
    delete!(mod.used, gv)
    @test isempty(mod.used)
    @test !haskey(mod.globals, "llvm.used")

    let gvars = mod.globals
        @test gv in gvars
        erase!(gv)
        @test isempty(gvars)
    end
end

@dispose ctx=Context() mod=LLVM.Module("SomeModule") begin
    st = LLVM.StructType("SomeType")
    gv = GlobalVariable(mod, st, "SomeGlobal")

    init = null(st)
    gv.initializer = init
    @test gv.initializer == init
end

@dispose ctx=Context() mod=LLVM.Module("SomeModule") begin
    gv = GlobalVariable(mod, LLVM.Int32Type(), "SomeGlobal", 1)

    @test gv.value_type isa LLVM.PointerType
    @test gv.value_type.addrspace == 1

    @test gv.global_value_type == LLVM.Int32Type()
end

# global aliases
@dispose ctx=Context() mod=LLVM.Module("SomeModule") begin
    gv = GlobalVariable(mod, LLVM.Int32Type(), "SomeGlobal")
    gv.initializer = ConstantInt(Int32(42))

    ga = GlobalAlias(mod, LLVM.Int32Type(), gv, "SomeAlias")
    @test ga isa GlobalAlias
    @test ga isa GlobalValue
    @test !(ga isa LLVM.GlobalObject)
    show(devnull, ga)

    @test ga.name == "SomeAlias"
    @test ga.parent == mod
    @test ga.global_value_type == LLVM.Int32Type()
    @test ga.value_type == gv.value_type
    @test ga.linkage == LLVM.API.LLVMExternalLinkage
    @test ga.aliasee == gv

    # the type-inferring constructor
    ft = LLVM.FunctionType(LLVM.VoidType())
    fn = LLVM.Function(mod, "SomeFunction", ft)
    @dispose builder=IRBuilder() begin
        position!(builder, LLVM.at_end(BasicBlock(fn, "entry")))
        ret!(builder)
    end
    fa = GlobalAlias(mod, fn, "SomeFunctionAlias")
    @test fa.global_value_type == ft
    @test fa.aliasee == fn

    # aliasee can be changed, but only to a value of the same type
    other_gv = GlobalVariable(mod, LLVM.Int32Type(), "SomeOtherGlobal")
    other_gv.initializer = ConstantInt(Int32(0))
    ga.aliasee = other_gv
    @test ga.aliasee == other_gv
    as1_gv = GlobalVariable(mod, LLVM.Int32Type(), "SomeAS1Global", 1)
    @test_throws ArgumentError ga.aliasee = as1_gv
    @test_throws ArgumentError GlobalAlias(mod, LLVM.Int32Type(), ConstantInt(Int32(0)), "BadAlias")
    if supports_typed_pointers(ctx)
        @test_throws ArgumentError GlobalAlias(mod, LLVM.Int64Type(), gv, "BadAlias")
    end

    # the address space is taken from the aliasee
    as1_gv.initializer = ConstantInt(Int32(0))
    as1_ga = GlobalAlias(mod, as1_gv, "SomeAS1Alias")
    @test as1_ga.value_type.addrspace == 1
    as0_ga = GlobalAlias(mod, LLVM.Int32Type(),
                         const_addrspacecast(as1_gv, LLVM.PointerType(LLVM.Int32Type())),
                         "SomeAS0Alias")
    @test as0_ga.value_type.addrspace == 0
    @test as0_ga.aliasee isa ConstantExpr

    @test verify(mod) === nothing
end

# aliases that don't refer to anything yet
@dispose ctx=Context() mod=LLVM.Module("SomeModule") begin
    gv = GlobalVariable(mod, LLVM.Int32Type(), "SomeAS2Global", 2)
    gv.initializer = ConstantInt(Int32(42))

    ga = GlobalAlias(mod, LLVM.Int32Type(), "SomeAlias"; addrspace=2)
    @test ga.global_value_type == LLVM.Int32Type()
    @test ga.value_type.addrspace == 2
    @test ga.aliasee === nothing
    ga.aliasee = gv
    @test ga.aliasee == gv
    @test verify(mod) === nothing

    # dropping the aliasee releases the use of the global
    ga.aliasee = nothing
    @test ga.aliasee === nothing
    @test isempty(gv.uses)
    erase!(ga)
    erase!(gv)
    @test isempty(mod.globals)
end

# comdats
@dispose ctx=Context() mod=LLVM.Module("SomeModule") begin
    gv = GlobalVariable(mod, LLVM.Int32Type(), "SomeGlobal")
    gv.initializer = ConstantInt(Int32(42))
    @test gv.comdat === nothing

    c = Comdat(mod, "SomeComdat")
    @test c.name == "SomeComdat"
    @test c.selection_kind == LLVM.ComdatSelectionKind.Any
    @test Comdat(mod, "SomeComdat") == c
    show(devnull, c)

    c.selection_kind = LLVM.ComdatSelectionKind.NoDeduplicate
    @test c.selection_kind == LLVM.ComdatSelectionKind.NoDeduplicate
    gv.comdat = c
    @test gv.comdat == c
    @test occursin("comdat(\$SomeComdat)", string(gv))
    @test occursin("\$SomeComdat = comdat nodeduplicate", string(mod))

    fn = LLVM.Function(mod, "SomeFunction", LLVM.FunctionType(LLVM.VoidType()))
    fn.comdat = c
    @test fn.comdat == c

    gv.comdat = nothing
    @test gv.comdat === nothing
end

# global ifuncs
@dispose ctx=Context() mod=LLVM.Module("SomeModule") begin
    ft = LLVM.FunctionType(LLVM.Int32Type())
    impl = LLVM.Function(mod, "impl", ft)
    other_impl = LLVM.Function(mod, "other_impl", ft)
    resolver_ft = LLVM.FunctionType(impl.value_type)
    resolver_fn = LLVM.Function(mod, "resolver", resolver_ft)
    other_resolver_fn = LLVM.Function(mod, "other_resolver", resolver_ft)
    @dispose builder=IRBuilder() begin
        for (f, ret) in ((impl, ConstantInt(Int32(0))), (other_impl, ConstantInt(Int32(1))),
                         (resolver_fn, impl), (other_resolver_fn, other_impl))
            position!(builder, LLVM.at_end(BasicBlock(f, "entry")))
            ret!(builder, ret)
        end
    end

    ifunc = GlobalIFunc(mod, ft, resolver_fn, "SomeIFunc")
    @test ifunc isa GlobalIFunc
    @test ifunc isa LLVM.GlobalObject
    show(devnull, ifunc)

    @test ifunc.name == "SomeIFunc"
    @test ifunc.global_value_type == ft
    @test ifunc.resolver == resolver_fn

    ifunc.resolver = other_resolver_fn
    @test ifunc.resolver == other_resolver_fn
    as1_gv = GlobalVariable(mod, LLVM.Int32Type(), "SomeAS1Global", 1)
    @test_throws ArgumentError ifunc.resolver = as1_gv
    @test_throws ArgumentError GlobalIFunc(mod, ft, ConstantInt(Int32(0)), "BadIFunc")

    @test verify(mod) === nothing

    @test ifunc in mod.ifuncs
    erase!(ifunc)
    @test isempty(mod.ifuncs)
end

# aliases and ifuncs are recognized when encountered as operands
@dispose ctx=Context() mod=LLVM.Module("SomeModule") builder=IRBuilder() begin
    gv = GlobalVariable(mod, LLVM.Int32Type(), "SomeGlobal")
    gv.initializer = ConstantInt(Int32(42))
    ga = GlobalAlias(mod, gv, "SomeAlias")

    ft = LLVM.FunctionType(LLVM.Int32Type())
    fn = LLVM.Function(mod, "SomeFunction", ft)
    resolver_fn = LLVM.Function(mod, "resolver", LLVM.FunctionType(fn.value_type))
    position!(builder, LLVM.at_end(BasicBlock(resolver_fn, "entry")))
    ret!(builder, fn)
    ifunc = GlobalIFunc(mod, ft, resolver_fn, "SomeIFunc")

    position!(builder, LLVM.at_end(BasicBlock(fn, "entry")))
    ld = load!(builder, LLVM.Int32Type(), ga)
    call = call!(builder, ft, ifunc)
    ret!(builder, add!(builder, ld, call))

    @test ld.operands[1] isa GlobalAlias
    @test ld.operands[1] == ga
    @test call.called_operand isa GlobalIFunc
    @test call.called_operand == ifunc
    @test ga in [use.user for use in gv.uses]

    @test verify(mod) === nothing
end

end


@testset "metadata" begin

# metadata kinds
@dispose ctx=Context() begin
    # the fixed kinds are public, and have the IDs of LLVM's kinds with those names
    for (sym, name) in LLVM.fixed_md_kind_names
        @test isdefined(LLVM.IR, sym)
        @test MDKind(name) == getfield(LLVM, sym)
    end
    @test MDKind(SubString("tbaa")) == MD_tbaa

    # other kinds are specific to a context
    kind = MDKind("some.kind")
    @dispose other_ctx=Context() mod=LLVM.Module("SomeModule") begin
        MDKind("another.kind")
        @test MDKind("some.kind"; context=ctx) == kind

        # names are looked up in the context of the object whose metadata is accessed
        gv = GlobalVariable(mod, LLVM.Int32Type(), "gv")
        md = MDNode([MDString("x")])
        @test isempty(collect(gv.metadata))
        @test !haskey(gv.metadata, "missing")
        context!(ctx) do
            gv.metadata["another.kind"] = md
            @test length(collect(gv.metadata)) == 1
            @test haskey(gv.metadata, "another.kind")
            @test gv.metadata["another.kind"] == md
            @test gv.metadata[MDKind("another.kind"; context=other_ctx)] == md
            delete!(gv.metadata, "another.kind")
            @test !haskey(gv.metadata, "another.kind")
        end

        # global objects can have several attachments of the same kind
        md2 = MDNode([MDString("y")])
        @test add_metadata!(gv, MD_dbg, md) === gv
        add_metadata!(gv, "dbg", md2)
        @test collect(gv.metadata) == [MD_dbg => md, MD_dbg => md2]
        gv.metadata[MD_dbg] = md
        @test collect(gv.metadata) == [MD_dbg => md]
    end
end

# dropping the metadata that may not hold elsewhere
@dispose ctx=Context() mod=parse(LLVM.Module, let ptr = supports_typed_pointers() ? "i64*" : "ptr"; """
    define i64 @f($ptr %p) !dbg !4 {
      %v = load i64, $ptr %p, !range !0, !noundef !1, !custom !1, !dbg !7
      ret i64 %v
    }
    !llvm.module.flags = !{!3}
    !llvm.dbg.cu = !{!2}
    !0 = !{i64 0, i64 10}
    !1 = !{}
    !2 = distinct !DICompileUnit(language: DW_LANG_C99, file: !5, emissionKind: FullDebug)
    !3 = !{i32 2, !"Debug Info Version", i32 3}
    !4 = distinct !DISubprogram(name: "f", scope: !5, file: !5, type: !6, unit: !2, spFlags: DISPFlagDefinition)
    !5 = !DIFile(filename: "f.c", directory: "/")
    !6 = !DISubroutineType(types: !{})
    !7 = !DILocation(line: 1, scope: !4)""" end) begin
    load = first(mod.functions["f"].entry.instructions)
    @test drop_unknown_metadata!(load, [MD_noundef, "custom"]) == load
    @test haskey(load.metadata, MD_noundef)
    @test haskey(load.metadata, "custom")
    @test !haskey(load.metadata, MD_range)
    @test drop_unknown_metadata!(load) == load
    @test collect(keys(load.metadata)) == [MD_dbg]
    @test load.debug_location !== nothing
end

# copying the metadata of an instruction
@dispose ctx=Context() mod=parse(LLVM.Module, let ptr = supports_typed_pointers() ? "i64*" : "ptr"; """
    define i64 @f($ptr %p) !dbg !4 {
      %a = load i64, $ptr %p, !range !0, !custom !1, !dbg !7
      %b = load i64, $ptr %p, !noundef !1, !dbg !8
      %c = load i64, $ptr %p
      %d = load i64, $ptr %p, !custom !1
      %e = load i64, $ptr %p, !dbg !8
      %g = load i64, $ptr %p, !range !9
      %h = load i64, $ptr %p
      ret i64 %a
    }
    !llvm.module.flags = !{!3}
    !llvm.dbg.cu = !{!2}
    !0 = !{i64 0, i64 10}
    !1 = !{}
    !2 = distinct !DICompileUnit(language: DW_LANG_C99, file: !5, emissionKind: FullDebug)
    !3 = !{i32 2, !"Debug Info Version", i32 3}
    !4 = distinct !DISubprogram(name: "f", scope: !5, file: !5, type: !6, unit: !2, spFlags: DISPFlagDefinition)
    !5 = !DIFile(filename: "f.c", directory: "/")
    !6 = !DISubroutineType(types: !{})
    !7 = !DILocation(line: 1, scope: !4)
    !8 = !DILocation(line: 2, scope: !4)
    !9 = !{i64 5, i64 6}""" end) begin
    a, b, c, d, e, g, h = collect(mod.functions["f"].entry.instructions)
    loc_a, loc_b = a.debug_location, b.debug_location

    # everything, including the debug location
    @test copy_metadata!(c, a) === c
    @test c.metadata[MD_range] == a.metadata[MD_range]
    @test haskey(c.metadata, "custom")
    @test c.debug_location == loc_a

    # only the given kinds; other metadata of the destination is kept
    @test copy_metadata!(b, a, [MD_range, "custom"]) === b
    @test haskey(b.metadata, MD_range)
    @test haskey(b.metadata, "custom")
    @test haskey(b.metadata, MD_noundef)
    @test b.debug_location == loc_b
    copy_metadata!(b, a, [MD_dbg])
    @test b.debug_location == loc_a

    # attachments of the same kind are overwritten
    copy_metadata!(g, a)
    @test g.metadata[MD_range] == a.metadata[MD_range]

    # a source without any metadata changes nothing
    copy_metadata!(b, h)
    @test b.debug_location == loc_a
    @test haskey(b.metadata, MD_noundef)

    # a source without debug location, but with other metadata
    copy_metadata!(e, d)
    @test haskey(e.metadata, "custom")
    if LLVM.version() >= v"21"
        @test e.debug_location == loc_b
    else
        @test e.debug_location === nothing
    end
end

@dispose ctx=Context() begin
    str = MDString("foo")
    @test String(str) == "foo"

    # wrap as Value
    val = Value(str)
    @test val isa LLVM.MetadataAsValue

    # back to Metadata
    md = Metadata(val)
    @test md == str

    # more specific conversion
    @test convert(MDString, val) == str
end

@dispose ctx=Context() begin
    int = ConstantInt(42)
    @test convert(Int, int) == 42

    # wrap as Metadata
    md = Metadata(int)
    @test md isa LLVM.ValueAsMetadata

    # back to Value
    val = Value(md)
    @test val == int

    # more specific conversion
    @test convert(ConstantInt, val) == int
end

@dispose ctx=Context() mod=LLVM.Module("SomeModule") begin
    ft = LLVM.FunctionType(LLVM.VoidType())
    f1 = LLVM.Function(mod, "f1", ft)

    push!(get!(mod.metadata, "function").operands, MDNode([f1]))
    @test Value(mod.metadata["function"].operands[1].operands[1]) == f1

    f2 = LLVM.Function(mod, "f2", ft)
    replace_metadata_uses!(f1, f2)
    @test Value(mod.metadata["function"].operands[1].operands[1]) == f2
end

# different type; requires a hack
@dispose ctx=Context() mod=LLVM.Module("SomeModule") begin
    ft1 = LLVM.FunctionType(LLVM.VoidType())
    f1 = LLVM.Function(mod, "f1", ft1)

    push!(get!(mod.metadata, "function").operands, MDNode([f1]))
    @test Value(mod.metadata["function"].operands[1].operands[1]) == f1

    ft2 = LLVM.FunctionType(LLVM.Int32Type())
    f2 = LLVM.Function(mod, "f2", ft2)
    replace_metadata_uses!(f1, f2)
    @test Value(mod.metadata["function"].operands[1].operands[1]) == f2
end

# values of different types in function-local metadata
@dispose ctx=Context() mod=LLVM.Module("SomeModule") builder=IRBuilder() begin
    ft = LLVM.FunctionType(LLVM.VoidType(), [LLVM.Int32Type(), LLVM.Int64Type()])
    f = LLVM.Function(mod, "f", ft)
    position!(builder, LLVM.at_end(BasicBlock(f, "entry")))
    x, y = f.parameters
    inst = ret!(builder)
    inst.metadata["foo"] = MDNode([Metadata(x)])
    if LLVM.version() >= v"18"
        replace_metadata_uses!(x, y)
        @test Value(inst.metadata["foo"].operands[1]) == y
    else
        @test_throws ArgumentError replace_metadata_uses!(x, y)
    end
end

# instruction attachments are looked up and attached as nodes, also those with a single
# constant operand (which LLVM's C API turns into that constant)
@dispose ctx=Context() begin
    mod = parse(LLVM.Module, """
        declare void @f()
        define void @g() {
          call void @f(), !foo !0, !bar !1, !baz !2
          ret void
        }
        !0 = !{i64 1}
        !1 = distinct !{i64 1}
        !2 = !{i64 1, i64 2}
        """)
    call, ret = collect(mod.functions["g"].entry.instructions)
    attachments = Dict(call.metadata)
    for kind in ("foo", "bar", "baz")
        md = call.metadata[kind]
        @test md isa MDTuple
        @test md == attachments[MDKind(kind)]
        ret.metadata[kind] = md
        @test ret.metadata[kind] == md
    end
    @test string(ret) == "  ret void, !foo !0, !bar !1, !baz !2"
    delete!(ret.metadata, "bar")
    @test !haskey(ret.metadata, "bar")
    @test get(ret.metadata, "bar", nothing) === nothing
    @test get(ret.metadata, LLVM.MD_tbaa, 42) == 42
    @test get(ret.metadata, "foo", nothing) == call.metadata["foo"]
    dispose(mod)
end

@dispose ctx=Context() begin
    str = MDString("foo")
    node = MDNode([str])
    ops = node.operands
    @test length(ops) == 1
    @test ops[1] == str
end

# null metadata, represented as null pointers in the API, by `nothing` in Julia
@dispose ctx=Context() begin
    ir = """
            !0 = !{i32 42, null, !"string"}
            !foo = !{!0}
        """
    mod = parse(LLVM.Module, ir)

    foo_md = mod.metadata["foo"].operands[1]
    @test foo_md.operands[1] !== nothing
    @test foo_md.operands[2] === nothing
    @test foo_md.operands[3] !== nothing

    bar_md = MDNode([ConstantInt(Int32(42)), nothing, MDString("string")])
    @test foo_md == bar_md

    dispose(mod)
end

@testset "debuginfo" begin

@dispose ctx=Context() begin
    mod = parse(LLVM.Module, raw"""
        define double @test(i64 signext %0, double %1) !dbg !5 {
        top:
          %2 = sitofp i64 %0 to double, !dbg !7
          %3 = fadd double %2, %1, !dbg !18
          ret double %3, !dbg !17
        }

        !llvm.module.flags = !{!0, !1}
        !llvm.dbg.cu = !{!2}

        !0 = !{i32 2, !"Dwarf Version", i32 4}
        !1 = !{i32 1, !"Debug Info Version", i32 3}
        !2 = distinct !DICompileUnit(language: DW_LANG_Julia, file: !3, producer: "julia", isOptimized: true, runtimeVersion: 0, emissionKind: FullDebug, enums: !4, nameTableKind: GNU)
        !3 = !DIFile(filename: "promotion.jl", directory: ".")
        !4 = !{}
        !5 = distinct !DISubprogram(name: "+", linkageName: "julia_+_2055", scope: null, file: !3, line: 321, type: !6, scopeLine: 321, spFlags: DISPFlagDefinition | DISPFlagOptimized, unit: !2, retainedNodes: !4)
        !6 = !DISubroutineType(types: !4)
        !7 = !DILocation(line: 94, scope: !8, inlinedAt: !10)
        !8 = distinct !DISubprogram(name: "Float64;", linkageName: "Float64", scope: !9, file: !9, type: !6, spFlags: DISPFlagDefinition | DISPFlagOptimized, unit: !2, retainedNodes: !4)
        !9 = !DIFile(filename: "float.jl", directory: ".")
        !10 = !DILocation(line: 7, scope: !11, inlinedAt: !13)
        !11 = distinct !DISubprogram(name: "convert;", linkageName: "convert", scope: !12, file: !12, type: !6, spFlags: DISPFlagDefinition | DISPFlagOptimized, unit: !2, retainedNodes: !4)
        !12 = !DIFile(filename: "number.jl", directory: ".")
        !13 = !DILocation(line: 269, scope: !14, inlinedAt: !15)
        !14 = distinct !DISubprogram(name: "_promote;", linkageName: "_promote", scope: !3, file: !3, type: !6, spFlags: DISPFlagDefinition | DISPFlagOptimized, unit: !2, retainedNodes: !4)
        !15 = !DILocation(line: 292, scope: !16, inlinedAt: !17)
        !16 = distinct !DISubprogram(name: "promote;", linkageName: "promote", scope: !3, file: !3, type: !6, spFlags: DISPFlagDefinition | DISPFlagOptimized, unit: !2, retainedNodes: !4)
        !17 = !DILocation(line: 321, scope: !5)
        !18 = !DILocation(line: 326, scope: !19, inlinedAt: !17)
        !19 = distinct !DISubprogram(name: "+;", linkageName: "+", scope: !9, file: !9, type: !6, spFlags: DISPFlagDefinition | DISPFlagOptimized, unit: !2, retainedNodes: !4)""")

    fun = mod.functions["test"]
    bb = first(collect(fun.blocks))
    inst = first(collect(bb.instructions))

    @test haskey(inst.metadata, "dbg")
    loc = inst.metadata["dbg"]

    @test loc isa DILocation
    @test loc.line == 94
    @test loc.column == 0

    scope = loc.scope
    @test scope isa DISubprogram
    @test scope.line == 0
    @test scope.name == "Float64;"

    file = scope.file
    @test file isa DIFile
    @test file.filename == "float.jl"
    @test file.directory == "."
    @test file.source == ""

    loc = loc.inlined_at
    @test loc isa DILocation
    @test loc.line == 7

    loc = loc.inlined_at
    @test loc isa DILocation

    loc = loc.inlined_at
    @test loc isa DILocation

    loc = loc.inlined_at
    @test loc isa DILocation

    loc = loc.inlined_at
    @test loc === nothing

    dispose(mod)
end

end

end


@testset "module" begin

@dispose ctx=Context() begin
    @dispose mod=LLVM.Module("SomeModule") begin
        @test context(mod) == ctx

        @test mod.name == "SomeModule"
        mod.name = "SomeOtherName"
        @test mod.name == "SomeOtherName"

        # the source file name defaults to the name, but is a separate field
        @test mod.source_filename == "SomeModule"
        mod.source_filename = "some_file.ll"
        @test mod.source_filename == "some_file.ll"
        @test mod.name == "SomeOtherName"
        @test occursin("source_filename = \"some_file.ll\"", string(mod))
    end

    @dispose mod=parse(LLVM.Module, "source_filename = \"parsed.ll\"") begin
        @test mod.source_filename == "parsed.ll"
    end

    # the name of the input names the module, like the file that `opt` reads
    @dispose mod=parse(LLVM.Module, "source_filename = \"parsed.ll\""; name="input.ll") begin
        @test mod.name == "input.ll"
        @test mod.source_filename == "parsed.ll"
    end
    @dispose mod=parse(LLVM.Module, ""; name="input.ll") begin
        @test mod.name == "input.ll"
        @test mod.source_filename == "input.ll"
        bitcode = convert(Vector{UInt8}, mod)
        for lazy in (false, true)
            # a lazily-loaded module reads from the vector until it is disposed
            GC.@preserve bitcode begin
                @dispose mod2=parse(LLVM.Module, bitcode; lazy, name="input.bc") begin
                    @test mod2.name == "input.bc"
                    @test mod2.source_filename == "input.ll"
                end
            end
        end
    end
    err = try parse(LLVM.Module, "define"; name="input.ll") catch err; err end
    @test err isa LLVMException && startswith(err.info, "input.ll:1:")

    LLVM.Module("SomeModule") do mod
    end
end

@dispose ctx=Context() mod=LLVM.Module("SomeModule") begin
    clone = copy(mod)
    @test mod != clone
    @test context(clone) == ctx
    dispose(clone)

    show(devnull, mod)

    asm = mod.inline_asm
    @test isempty(asm)
    @test String(asm) == ""
    @test push!(asm, "nop") === asm
    @test !isempty(asm)
    @test String(asm) == "nop\n"   # fragments are terminated by a newline
    push!(mod.inline_asm, SubString("nop; ret", 1, 3), "ret\n")
    @test String(asm) == string(asm) == "nop\nnop\nret\n"
        @test occursin(r"(?s)module asm.*\"ret\"", string(mod))
    @test repr(asm) == "ModuleInlineAsm(\"SomeModule\"): \"nop\\nnop\\nret\\n\""
    @test empty!(asm) === asm
    @test isempty(asm)
    # replacing the assembly, by emptying before adding
    push!(empty!(push!(asm, "nop")), "ret")
    @test String(asm) == "ret\n"

    dummyTriple = "SomeTriple"
    mod.triple = dummyTriple
    @test mod.triple == dummyTriple

    dummyLayout = "e-p:64:64:64"
    mod.datalayout = dummyLayout
    @test string(mod.datalayout) == dummyLayout

    md = Metadata(ConstantInt(42))

    mod_flags = mod.flags
    mod_flags["foobar", LLVM.API.LLVMModuleFlagBehaviorError] = md

    @test occursin("!llvm.module.flags = !{!0}", string(mod))
    @test occursin(r"!0 = !\{i\d+ 1, !\"foobar\", i\d+ 42\}", string(mod))

    @test mod_flags["foobar"] == md
    @test_throws KeyError mod_flags["foobaz"]

    @test mod.sdk_version === nothing
    mod.sdk_version = v"1.2.3"
    @test mod.sdk_version == v"1.2.3"
end

# metadata iteration
@dispose ctx=Context() mod=LLVM.Module("SomeModule") begin
    node = MDNode([MDString("SomeMDString")])

    let mds = mod.metadata
        @test keytype(mds) == String
        @test valtype(mds) == NamedMDNode

        @test !haskey(mds, "SomeMDNode")
        @test_throws KeyError mds["SomeMDNode"]
        @test get(mds, "SomeMDNode", nothing) === nothing
        @test isempty(mds) && length(mds) == 0
        @test !(node in get!(mds, "SomeMDNode").operands)
        @test haskey(mds, "SomeMDNode")
        @test get(mds, "SomeMDNode", nothing) == mds["SomeMDNode"]
        @test length(mds) == 1
        @test first(mds) == ("SomeMDNode" => mds["SomeMDNode"])

        ops = mds["SomeMDNode"].operands
        @test push!(ops, node) === ops
        @test node in mds["SomeMDNode"].operands

        # the operands are a view of the named metadata node
        other = MDNode([MDString("SomeOtherMDString")])
        push!(ops, other)
        @test length(ops) == 2
        @test ops == [node, other]
        @test ops[2] == other
        @test_throws BoundsError ops[3]

        ops[1] = other
        @test mds["SomeMDNode"].operands == [other, other]
        @test_throws BoundsError ops[3] = node

        @test empty!(ops) === ops
        @test isempty(ops)
        @test isempty(mds["SomeMDNode"].operands)

        push!(ops, node)
        @test mds["SomeMDNode"].operands == [node]
        @test collect(ops) == [node]
    end
end

# global variable iteration
@dispose ctx=Context() mod=LLVM.Module("SomeModule") begin
    dummygv = GlobalVariable(mod, LLVM.Int32Type(), "SomeGlobal")

    let gvs = mod.globals
        @test eltype(gvs) == typeof(dummygv)

        @test first(gvs) == dummygv
        @test last(gvs) == dummygv

        for gv in gvs
            @test gv == dummygv
        end

        @test collect(gvs) == [dummygv]

        @test haskey(gvs, "SomeGlobal")
        @test gvs["SomeGlobal"] == dummygv

        @test !haskey(gvs, "SomeOtherGlobal")
        @test_throws KeyError gvs["SomeOtherGlobal"]
        @test get(gvs, "SomeGlobal", nothing) == dummygv
        @test get(gvs, "SomeOtherGlobal", nothing) === nothing
    end
end

# global variable ordering
@dispose ctx=Context() mod=LLVM.Module("SomeModule") begin
    c = GlobalVariable(mod, LLVM.Int32Type(), "c")
    a = GlobalVariable(mod, LLVM.Int32Type(), "a")
    b = GlobalVariable(mod, LLVM.Int32Type(), "b")
    gvs = mod.globals

    @test [gv.name for gv in gvs] == ["c", "a", "b"]
    @test move!(b, LLVM.before(c)) === b
    @test [gv.name for gv in gvs] == ["b", "c", "a"]
    move!(b, LLVM.after(a))
    @test [gv.name for gv in gvs] == ["c", "a", "b"]
    move!(a, LLVM.before(a))
    @test [gv.name for gv in gvs] == ["c", "a", "b"]
    move!(b, LLVM.at_begin(gvs))
    @test [gv.name for gv in gvs] == ["b", "c", "a"]
    move!(b, LLVM.at_end(gvs))
    @test [gv.name for gv in gvs] == ["c", "a", "b"]
    @test length(collect(gvs)) == 3

    @test sort!(gvs) === gvs
    @test [gv.name for gv in gvs] == ["a", "b", "c"]
    @test sort!(gvs; rev=true) === gvs
    @test [gv.name for gv in gvs] == ["c", "b", "a"]
    @test all(haskey(gvs, name) for name in ("a", "b", "c"))
    @test occursin(r"(?s)@c.*@b.*@a", string(mod))
end

# global alias and ifunc iteration
@dispose ctx=Context() mod=LLVM.Module("SomeModule") begin
    gv = GlobalVariable(mod, LLVM.Int32Type(), "SomeGlobal")
    ft = LLVM.FunctionType(gv.value_type)
    resolver_fn = LLVM.Function(mod, "resolver", ft)
    @dispose builder=IRBuilder() begin
        position!(builder, LLVM.at_end(BasicBlock(resolver_fn, "entry")))
        ret!(builder, null(gv.value_type))
    end

    # names are unique across all global values, so use a different prefix for each kind
    for (iter, T, create) in
        ((mod.aliases, GlobalAlias, name -> GlobalAlias(mod, gv, "alias_$name")),
         (mod.ifuncs, GlobalIFunc,
          name -> GlobalIFunc(mod, LLVM.FunctionType(LLVM.VoidType()), resolver_fn, "ifunc_$name")))
        @test eltype(iter) == T
        @test isempty(iter)
        @test_throws BoundsError first(iter)
        @test_throws BoundsError last(iter)

        x = create("x")
        y = create("ÿ")
        @test endswith(y.name, "_ÿ")
        @test !isempty(iter)
        @test collect(iter) == [x, y]
        @test first(iter) == x
        @test last(iter) == y
        @test x.next == y
        @test y.next === nothing
        @test y.prev == x
        @test x.prev === nothing

        @test haskey(iter, y.name)
        @test iter[y.name] == y
        @test !haskey(iter, "z")
        @test_throws KeyError iter["z"]
        @test get(iter, y.name, nothing) == y
        @test get(iter, "z", nothing) === nothing
    end

    # aliases and ifuncs are not global variables or functions
    @test collect(mod.globals) == [gv]
    @test collect(mod.functions) == [resolver_fn]
end

# function iteration
@dispose ctx=Context() mod=LLVM.Module("SomeModule") begin
    st = LLVM.StructType("SomeType")
    elements!(st, [LLVM.Int32Type()])
    ft = LLVM.FunctionType(st, [st])
    @test isempty(mod.functions)

    @test_throws BoundsError first(mod.functions)
    @test_throws BoundsError last(mod.functions)

    dummyfn = LLVM.Function(mod, "SomeFunction", ft)
    let fns = mod.functions
        @test eltype(fns) == LLVM.Function

        @test !isempty(fns)

        @test first(fns) == dummyfn
        @test last(fns) == dummyfn

        for fn in fns
            @test fn == dummyfn
        end

        @test collect(fns) == [dummyfn]

        @test haskey(fns, "SomeFunction")
        @test fns["SomeFunction"] == dummyfn

        @test !haskey(fns, "SomeOtherFunction")
        @test_throws KeyError fns["SomeOtherFunction"]
        @test get(fns, "SomeFunction", nothing) == dummyfn
        @test get(fns, "SomeOtherFunction", nothing) === nothing
    end

    anotherfn = LLVM.Function(mod, "SomeOtherFunction", ft)
    @test first(mod.functions) == dummyfn
    @test last(mod.functions) == anotherfn
    @test dummyfn.prev === nothing
    @test dummyfn.next == anotherfn
    @test anotherfn.prev == dummyfn
    @test anotherfn.next === nothing
end

# copying the attributes of functions and global variables
@dispose ctx=Context() mod=LLVM.Module("SomeModule") begin
    ft = LLVM.FunctionType(LLVM.VoidType(), [LLVM.Int32Type()])
    src = LLVM.Function(mod, "src", ft)
    src.linkage = LLVM.API.LLVMInternalLinkage
    src.callconv = LLVM.API.LLVMFastCallConv
    src.section = "foo"
    src.gc = "bar"
    push!(src.function_attributes, EnumAttribute(:nounwind))
    push!(src.parameter_attributes[1], EnumAttribute(:noundef))

    dest = LLVM.Function(mod, "dest", ft)
    @test copy_attributes!(dest, src) === dest
    @test dest.callconv == LLVM.API.LLVMFastCallConv
    @test dest.section == "foo"
    @test dest.gc == "bar"
    @test haskey(dest.function_attributes, :nounwind)
    @test haskey(dest.parameter_attributes[1], :noundef)
    @test dest.linkage == LLVM.API.LLVMExternalLinkage
    @test dest.name == "dest"

    src = GlobalVariable(mod, LLVM.Int32Type(), "src_gv")
    src.threadlocal = true
    src.externally_initialized = true
    src.alignment = 16
    dest = GlobalVariable(mod, LLVM.Int32Type(), "dest_gv")
    @test copy_attributes!(dest, src) === dest
    @test dest.threadlocal
    @test dest.externally_initialized
    @test dest.alignment == 16

    src = GlobalAlias(mod, LLVM.Int32Type(), "src_ga")
    src.visibility = LLVM.Visibility.Hidden
    src.unnamed_addr = LLVM.UnnamedAddr.Global
    dest = GlobalAlias(mod, LLVM.Int32Type(), "dest_ga")
    @test copy_attributes!(dest, src) === dest
    @test dest.visibility == LLVM.Visibility.Hidden
    @test dest.unnamed_addr == LLVM.UnnamedAddr.Global
    @test dest.aliasee === nothing
end

# erasing named metadata
@dispose ctx=Context() mod=LLVM.Module("SomeModule") begin
    push!(get!(mod.metadata, "foo").operands, MDNode([MDString("x")]))
    get!(mod.metadata, "bar")
    @test delete!(mod.metadata, "foo") isa LLVM.ModuleMetadataIterator
    @test !haskey(mod.metadata, "foo")
    @test !occursin("!foo", string(mod))
    @test collect(keys(mod.metadata)) == ["bar"]
    # like a dictionary, deleting a missing key does nothing
    delete!(mod.metadata, "foo")
    @test collect(keys(mod.metadata)) == ["bar"]
end

# strings are passed to LLVM by their number of bytes, not characters
@dispose ctx=Context() mod=LLVM.Module("SomeModule") begin
    @test String(MDString("é")) == "é"
    mod.name = "módulo"
    @test mod.name == "módulo"
    mod.source_filename = "fichier.ll"
    @test mod.source_filename == "fichier.ll"
    push!(get!(mod.metadata, "métadonnées").operands, MDNode([MDString("x")]))
    @test haskey(mod.metadata, "métadonnées")
    mod.flags["drapeau", LLVM.ModuleFlagBehavior.Error] = Metadata(ConstantInt(Int32(1)))
    @test haskey(mod.flags, "drapeau")
    @test SyncScope("portée").name == "portée"
    @test OperandBundle("étiquette").tag == "étiquette"
end

# looking up or declaring functions
@dispose ctx=Context() mod=LLVM.Module("SomeModule") begin
    ft = LLVM.FunctionType(LLVM.VoidType())
    other_ft = LLVM.FunctionType(LLVM.Int32Type(), [LLVM.Int32Type()])

    # the function is declared when it doesn't exist
    calls = Ref(0)
    f = get!(mod.functions, "f") do
        calls[] += 1
        f = LLVM.Function(mod, "f", ft)
        push!(f.function_attributes, EnumAttribute(:noreturn))
        f
    end
    @test f isa LLVM.Function
    @test f.name == "f"
    @test isdeclaration(f)
    @test calls[] == 1
    @test haskey(f.function_attributes, :noreturn)

    # an existing function is returned as is, even if it has another type
    @test get!(() -> error("should not be called"), mod.functions, "f") == f
    @test get!(() -> LLVM.Function(mod, "f", other_ft), mod.functions, "f") == f
    @test f.function_type == ft
    @test collect(mod.functions) == [f]

    # the function needs to be created in the module, with the requested name
    @test_throws ArgumentError get!(() -> LLVM.Function(mod, "g", ft), mod.functions, "h")
    @test_throws ArgumentError get!(() -> nothing, mod.functions, "h")

    # the global values of a module share a namespace
    gv = GlobalVariable(mod, LLVM.Int32Type(), "gv")
    @test_throws "already contains a global variable" get!(mod.functions, "gv") do
        error("should not be called")
    end
    @test_throws "already contains a function" get!(mod.globals, "f") do
        error("should not be called")
    end

    # the same works for global variables
    @test get!(() -> error("should not be called"), mod.globals, "gv") == gv
    counter = get!(mod.globals, "counter") do
        GlobalVariable(mod, LLVM.Int64Type(), "counter")
    end
    @test counter isa GlobalVariable
    @test mod.globals["counter"] == counter
end

# function ordering
@dispose ctx=Context() mod=LLVM.Module("SomeModule") begin
    ft = LLVM.FunctionType(LLVM.VoidType())
    c = LLVM.Function(mod, "c", ft)
    a = LLVM.Function(mod, "a", ft)
    b = LLVM.Function(mod, "b", ft)
    fns = mod.functions

    @test [f.name for f in fns] == ["c", "a", "b"]
    @test move!(b, LLVM.before(c)) === b
    @test [f.name for f in fns] == ["b", "c", "a"]
    move!(b, LLVM.after(a))
    @test [f.name for f in fns] == ["c", "a", "b"]
    move!(a, LLVM.after(a))
    @test [f.name for f in fns] == ["c", "a", "b"]
    move!(b, LLVM.at_begin(fns))
    @test [f.name for f in fns] == ["b", "c", "a"]
    move!(b, LLVM.at_end(fns))
    @test [f.name for f in fns] == ["c", "a", "b"]
    @test length(collect(fns)) == 3

    @test sort!(fns) === fns
    @test [f.name for f in fns] == ["a", "b", "c"]
    @test sort!(fns; rev=true) === fns
    @test [f.name for f in fns] == ["c", "b", "a"]
    @test all(haskey(fns, name) for name in ("a", "b", "c"))
    @test occursin(r"(?s)@c.*@b.*@a", string(mod))
end

# textual IR
@dispose ctx=Context() builder=IRBuilder() source_mod=LLVM.Module("SomeModule") begin
    invalid_ir = "invalid"
    @test_throws LLVMException parse(LLVM.Module, invalid_ir)

    ft = LLVM.FunctionType(LLVM.VoidType())
    fn = LLVM.Function(source_mod, "SomeFunction", ft)

    entry = BasicBlock(fn, "entry")
    position!(builder, LLVM.at_end(entry))

    ret!(builder)

    verify(source_mod)


    ir = string(source_mod)

    let
        mod = parse(LLVM.Module, ir)
        verify(mod)
        @test haskey(mod.functions, "SomeFunction")
        dispose(mod)
    end
end

# binary bitcode
@dispose ctx=Context() builder=IRBuilder() source_mod=LLVM.Module("SomeModule") begin
    invalid_bitcode = unsafe_wrap(Vector{UInt8}, "invalid")
    invalid_signature = LLVMException("Invalid bitcode signature")
    @test_throws invalid_signature parse(LLVM.Module, invalid_bitcode)
    @test_throws invalid_signature parse(LLVM.Module, invalid_bitcode; lazy=true)

    # contexts we did not create lack our diagnostic handler, which used to make
    # LLVM print the parse error and exit the process
    # (it may be allocated where a disposed context used to be, so don't let memcheck
    #  mistake it for that one)
    let foreign_ctx = LLVM.mark_untracked(Context(LLVM.API.LLVMContextCreate()))
        context!(foreign_ctx) do
            @test_throws invalid_signature parse(LLVM.Module, invalid_bitcode)
            @test_throws invalid_signature parse(LLVM.Module, invalid_bitcode; lazy=true)
        end
        LLVM.API.LLVMContextDispose(foreign_ctx)
    end

    ft = LLVM.FunctionType(LLVM.VoidType())
    fn = LLVM.Function(source_mod, "SomeFunction", ft)

    entry = BasicBlock(fn, "entry")
    position!(builder, LLVM.at_end(entry))

    ret!(builder)

    verify(source_mod)


    @dispose bitcode_buf = convert(MemoryBuffer, source_mod) begin
        @dispose mod=parse(LLVM.Module, bitcode_buf) begin
            verify(mod)
            @test haskey(mod.functions, "SomeFunction")
        end
    end


    let bitcode = convert(Vector{UInt8}, source_mod)
        @dispose mod = parse(LLVM.Module, bitcode) begin
            verify(mod)
            @test haskey(mod.functions, "SomeFunction")
        end

        # lazy parse: module header is read but function bodies stay deferred
        let lazy_bitcode = copy(bitcode)  # kept alive for the module's lifetime
            @dispose mod = parse(LLVM.Module, lazy_bitcode; lazy=true) begin
                verify(mod)
                @test haskey(mod.functions, "SomeFunction")
            end

            # the module takes ownership of the buffer, which is consumed
            @dispose membuf=MemoryBuffer(lazy_bitcode, "", false) begin
                @dispose mod = parse(LLVM.Module, membuf; lazy=true) begin
                    @test haskey(mod.functions, "SomeFunction")
                end
                @test_throws ArgumentError length(membuf)
            end
        end

        # a valid header followed by truncated contents fails deeper in the reader
        let truncated_bitcode = bitcode[1:end÷2]
            @test_throws LLVMException parse(LLVM.Module, truncated_bitcode)
            @test_throws LLVMException parse(LLVM.Module, truncated_bitcode; lazy=true)

            # the buffer is consumed, even on failure
            @dispose membuf=MemoryBuffer(truncated_bitcode) begin
                @test_throws LLVMException parse(LLVM.Module, membuf; lazy=true)
                @test_throws ArgumentError length(membuf)
            end
        end

        mktemp() do path, io
            mark(io)
            @test write(io, source_mod) > 0
            flush(io)
            reset(io)

            @test read(io) == bitcode
        end

        @test String(bitcode) == sprint(write, source_mod)
    end
end

# warnings of the bitcode reader are logged when it is done, as logging can switch tasks
@dispose ctx=Context() mod=LLVM.Module("SomeModule") begin
    # without the debug info version, parsing strips the debug info
    DIBuilder(mod) do dib
        file = LLVM.file!(dib, "test.jl", "/tmp")
        LLVM.compile_unit!(dib, LLVM.API.LLVMDWARFSourceLanguageJulia, file, "LLVM.jl Tests")
    end
    @dispose membuf=convert(MemoryBuffer, mod) begin
        # on Julia 1.10, changing the logger resets the current library
        read_bitcode() = LLVM.library!(() -> parse(LLVM.Module, membuf), membuf.library)
        warning = (:warn, r"ignoring debug info with an invalid version")
        @test_logs warning dispose(read_bitcode())
        @test_throws "cannot log" with_logger(read_bitcode, ThrowingLogger())
    end
end

end


@testset "function" begin

# address spaces
@dispose ctx=Context() mod=LLVM.Module("SomeModule") begin
    ft = LLVM.FunctionType(LLVM.VoidType())
    @test LLVM.Function(mod, "f", ft).value_type.addrspace == 0
    @test LLVM.Function(mod, "g", ft; addrspace=1).value_type.addrspace == 1
    mod.datalayout = "P2"
    @test LLVM.Function(mod, "h", ft).value_type.addrspace == 2
end

# remangling overloaded intrinsics after changing their signature
@dispose ctx=Context(; opaque_pointers=true) mod=LLVM.Module("SomeModule") begin
    T_ptr10 = LLVM.PointerType(10)
    T_ptr = LLVM.PointerType()
    args = [LLVM.Int64Type(), LLVM.Int1Type()]
    bad = LLVM.Function(mod, "llvm.memcpy.p10.p10.i64",
                        LLVM.FunctionType(LLVM.VoidType(), [T_ptr, T_ptr, args...]))
    good = remangle_intrinsic(bad)
    @test good isa LLVM.Function
    @test good.name == "llvm.memcpy.p0.p0.i64"
    @test good.function_type == bad.function_type
    @test isintrinsic(good, Intrinsic("llvm.memcpy"))
    @test remangle_intrinsic(good) === nothing

    # functions that aren't (overloaded) intrinsics
    @test remangle_intrinsic(LLVM.Function(mod, "foo", LLVM.FunctionType(LLVM.VoidType()))) === nothing
    @test remangle_intrinsic(LLVM.Function(mod, Intrinsic("llvm.trap"))) === nothing
    ok = LLVM.Function(mod, Intrinsic("llvm.memcpy"), [T_ptr10, T_ptr10, LLVM.Int32Type()])
    @test ok.name == "llvm.memcpy.p10.p10.i32"
    @test remangle_intrinsic(ok) === nothing
end

# personalities can be other constants referring to a function
@dispose ctx=Context() mod=LLVM.Module("SomeModule") begin
    ft = LLVM.FunctionType(LLVM.VoidType())
    fn = LLVM.Function(mod, "SomeFunction", ft)
    pers_fn = LLVM.Function(mod, "PersonalityFunction",
                            LLVM.FunctionType(LLVM.Int32Type(); vararg=true))

    pers_alias = GlobalAlias(mod, pers_fn, "PersonalityAlias")
    fn.personality = pers_alias
    @test fn.personality == pers_alias
    @test fn.personality isa GlobalAlias

    pers_cast = const_bitcast(pers_fn, LLVM.PointerType(LLVM.Int8Type()))
    fn.personality = pers_cast
    @test fn.personality == pers_cast
    if supports_typed_pointers(ctx)
        @test fn.personality isa ConstantExpr
    end
end

@dispose ctx=Context() mod=LLVM.Module("SomeModule") begin
    ft = LLVM.FunctionType(LLVM.VoidType(), [LLVM.Int32Type()])
    fn = LLVM.Function(mod, "SomeFunction", ft)

    show(devnull, fn)

    @test fn.personality === nothing
    pers_ft = LLVM.FunctionType(LLVM.Int32Type(); vararg=true)
    pers_fn = LLVM.Function(mod, "PersonalityFunction", ft)
    fn.personality = pers_fn
    @test fn.personality == pers_fn
    fn.personality = nothing
    @test fn.personality === nothing
    erase!(pers_fn)

    @test !isintrinsic(fn)

    @test fn.callconv == LLVM.API.LLVMCCallConv
    fn.callconv = LLVM.API.LLVMFastCallConv
    @test fn.callconv == LLVM.API.LLVMFastCallConv
    # calling conventions that the C API doesn't name can be used too, but named ones that
    # the version of LLVM in use lacks cannot
    fn.callconv = 71
    @test fn.callconv == 71
    if LLVM.version() >= v"18"
        @test !LLVM.isavailable(LLVM.CallConv.WebKitJS)
        @test_throws ArgumentError fn.callconv = LLVM.CallConv.WebKitJS
    end

    @test fn.gc == ""
    fn.gc = "SomeGC"
    @test fn.gc == "SomeGC"

    @test fn.alignment == 0
    fn.alignment = 16
    @test fn.alignment == 16
    @check_ir fn "align 16"
    @test_throws ArgumentError fn.alignment = 3
    fn.alignment = 0
    @test fn.alignment == 0

    let fns = mod.functions
        @test fn in fns
        erase!(fn)
        @test isempty(fns)
    end
end

# non-overloaded intrinsic
@dispose ctx=Context() mod=LLVM.Module("SomeModule") begin
    intr_ft = LLVM.FunctionType(LLVM.VoidType())
    intr_fn = LLVM.Function(mod, "llvm.trap", intr_ft)
    @test isintrinsic(intr_fn)

    intr = Intrinsic(intr_fn)
    @test repr(intr) == "Intrinsic(\"llvm.trap\")"

    @test !isoverloaded(intr)

    @test intr.name == "llvm.trap"

    ft = LLVM.FunctionType(intr)
    @test ft isa LLVM.FunctionType
    @test ft.return_type == LLVM.VoidType()

    fn = LLVM.Function(mod, intr)
    @test fn isa LLVM.Function

    if supports_typed_pointers(ctx)
        @test fn.value_type.element_type == ft
    end
    @test isintrinsic(fn)

    # LLVM would name the declaration after the types
    @test_throws ArgumentError LLVM.Function(mod, intr, [LLVM.Int32Type()])
    @test_throws ArgumentError LLVM.FunctionType(intr, [LLVM.Int32Type()])
    @test_throws ArgumentError LLVM.overloaded_name(intr, [LLVM.Int32Type()])
    @test !haskey(mod.functions, "llvm.trap.i32")

    @test intr == Intrinsic("llvm.trap")
end

# overloaded intrinsic
@dispose ctx=Context() mod=LLVM.Module("SomeModule") begin
    intr_ft = LLVM.FunctionType(LLVM.DoubleType(), [LLVM.DoubleType()])
    intr_fn = LLVM.Function(mod, "llvm.sin.f64", intr_ft)
    @test isintrinsic(intr_fn)

    intr = Intrinsic(intr_fn)
    @test repr(intr) == "Intrinsic(\"llvm.sin\")"

    @test isoverloaded(intr)

    @test intr.name == "llvm.sin"
    @test LLVM.overloaded_name(intr, [LLVM.DoubleType()]) == "llvm.sin.f64"

    ft = LLVM.FunctionType(intr, [LLVM.DoubleType()])
    @test ft isa LLVM.FunctionType
    @test ft.return_type == LLVM.DoubleType()

    fn = LLVM.Function(mod, intr, [LLVM.DoubleType()])
    @test fn isa LLVM.Function
    if supports_typed_pointers(ctx)
        @test fn.value_type.element_type == ft
    end
    @test isintrinsic(fn)

    # LLVM would crash without the types
    @test_throws ArgumentError LLVM.Function(mod, intr)
    @test_throws ArgumentError LLVM.FunctionType(intr)

    @test intr == Intrinsic("llvm.sin")
end

# intrinsics with several overloaded types, or that are overloaded on some versions of LLVM
@dispose ctx=Context() mod=LLVM.Module("SomeModule") begin
    T_ptr = LLVM.PointerType(LLVM.Int8Type())
    memcpy = Intrinsic("llvm.memcpy")
    fn = LLVM.Function(mod, memcpy, [T_ptr, T_ptr, LLVM.Int64Type()])
    @test fn.name == LLVM.overloaded_name(memcpy, [T_ptr, T_ptr, LLVM.Int64Type()])
    @test startswith(fn.name, "llvm.memcpy.p0")
    @test endswith(fn.name, ".i64")

    # `llvm.va_start` is overloaded on the pointer type since LLVM 19
    va_start = Intrinsic("llvm.va_start")
    @test isoverloaded(va_start) == (LLVM.version() >= v"19")
    types = isoverloaded(va_start) ? [T_ptr] : LLVMType[]
    fn = LLVM.Function(mod, va_start, types)
    @test fn.function_type == LLVM.FunctionType(va_start, types)
    @test isintrinsic(fn, va_start)
    @test LLVM.verify(mod) === nothing
end

# declaring intrinsics from their function type
@dispose ctx=Context() mod=LLVM.Module("SomeModule") begin
    T_double = LLVM.DoubleType()
    T_i32 = LLVM.Int32Type()
    powi = Intrinsic("llvm.powi")

    ft = LLVM.FunctionType(T_double, [T_double, T_i32])
    @test LLVM.overload_types(powi, ft) == [T_double, T_i32]
    fn = LLVM.Function(mod, powi, ft)
    @test fn.name == "llvm.powi.f64.i32"
    @test fn.function_type == ft
    @test isintrinsic(fn, powi)
    @test LLVM.Function(mod, powi, ft) == fn

    # vector overload
    T_vec = LLVM.VectorType(LLVM.FloatType(), 4)
    ft = LLVM.FunctionType(T_vec, [T_vec, T_i32])
    @test LLVM.overload_types(powi, ft) == [T_vec, T_i32]
    fn = LLVM.Function(mod, powi, ft)
    @test fn.name == "llvm.powi.v4f32.i32"
    @test fn.function_type == ft

    # invalid signatures
    bad = LLVM.FunctionType(T_i32, [T_double, T_i32])
    @test LLVM.overload_types(powi, bad) === nothing
    @test_throws ArgumentError LLVM.Function(mod, powi, bad)
    bad = LLVM.FunctionType(T_double, [T_double])
    @test LLVM.overload_types(powi, bad) === nothing
    bad = LLVM.FunctionType(T_double, [T_double, T_i32]; vararg=true)
    @test LLVM.overload_types(powi, bad) === nothing

    # non-overloaded intrinsic
    trap = Intrinsic("llvm.trap")
    ft = LLVM.FunctionType(LLVM.VoidType())
    @test LLVM.overload_types(trap, ft) == LLVMType[]
    fn = LLVM.Function(mod, trap, ft)
    @test fn.name == "llvm.trap"
    @test LLVM.overload_types(trap, LLVM.FunctionType(T_i32)) === nothing
    @test_throws ArgumentError LLVM.Function(mod, trap, LLVM.FunctionType(T_i32))

    @test LLVM.verify(mod) === nothing
end

# identifying intrinsics
@dispose ctx=Context() mod=LLVM.Module("SomeModule") begin
    trap = Intrinsic("llvm.trap")
    @test_throws ArgumentError Intrinsic("llvm.nonexisting")

    # non-throwing lookup, e.g., for intrinsics that only some LLVM versions know
    @test tryparse(Intrinsic, "llvm.trap") == trap
    @test tryparse(Intrinsic, SubString("llvm.trap")) == trap
    @test tryparse(Intrinsic, "llvm.nonexisting") === nothing
    @test tryparse(Intrinsic, "llvm.sin.f64") == Intrinsic("llvm.sin")
    @test parse(Intrinsic, "llvm.trap") == trap
    @test_throws ArgumentError parse(Intrinsic, "llvm.nonexisting")

    f = LLVM.Function(mod, trap)
    @test f.intrinsic == trap
    @test isintrinsic(f, trap)
    @test !isintrinsic(f, Intrinsic("llvm.debugtrap"))

    g = LLVM.Function(mod, "g", LLVM.FunctionType(LLVM.VoidType()))
    @test g.intrinsic === nothing
    @test !isintrinsic(g)
    @test !isintrinsic(g, trap)
    @test_throws ArgumentError Intrinsic(g)

    # any value can be checked
    @test !isintrinsic(ConstantInt(Int32(0)))
    @test !isintrinsic(ConstantInt(Int32(0)), trap)
end

# function and instruction attributes
@dispose ctx=Context() mod=LLVM.Module("SomeModule") builder=LLVM.IRBuilder() begin
    ft = LLVM.FunctionType(LLVM.VoidType(), [LLVM.Int32Type()])
    fn = LLVM.Function(mod, "SomeFunction", ft)
    caller = LLVM.Function(mod, "CallSomeFunction", ft)
    top = LLVM.BasicBlock(caller, "top")
    position!(builder, LLVM.at_end(top))
    instr = call!(builder, ft, fn, LLVM.Value[ fn.parameters... ])

    let attrs = fn.function_attributes, instr_attrs = instr.function_attributes
        @test eltype(attrs) == Attribute
        @test eltype(instr_attrs) == Attribute

        @test length(attrs) == 0
        @test length(instr_attrs) == 0

        let attr = EnumAttribute("sspreq", 0)
            @test attr.kind == :sspreq
            @test attr.value == 0
            push!(attrs, attr)
            @test collect(attrs) == [attr]

            delete!(attrs, attr)
            @test length(attrs) == 0
        end
        let instr_attr = EnumAttribute(:sspreq, 0)
            @test instr_attr.kind == :sspreq
            @test instr_attr.value == 0
            push!(instr_attrs, instr_attr)
            @test collect(instr_attrs) == [instr_attr]

            delete!(instr_attrs, instr_attr)
            @test length(instr_attrs) == 0
        end

        let attr = StringAttribute("nounwind", "")
            @test attr.kind == "nounwind"
            @test attr.value == ""
            push!(attrs, attr)
            @test collect(attrs) == [attr]

            delete!(attrs, attr)
            @test length(attrs) == 0
        end
        let instr_attr = StringAttribute("nounwind", "")
            @test instr_attr.kind == "nounwind"
            @test instr_attr.value == ""
            push!(instr_attrs, instr_attr)
            @test collect(instr_attrs) == [instr_attr]

            delete!(instr_attrs, instr_attr)
            @test length(instr_attrs) == 0
        end

        let attr = TypeAttribute("sret", LLVM.Int32Type())
            @test attr.kind == :sret
            @test attr.value ==  LLVM.Int32Type()

            push!(attrs, attr)
            @test collect(attrs) == [attr]

            delete!(attrs, attr)
            @test length(attrs) == 0
        end
        let instr_attr = TypeAttribute(:sret, LLVM.Int32Type())
            @test instr_attr.kind == :sret
            @test instr_attr.value ==  LLVM.Int32Type()

            push!(instr_attrs, instr_attr)
            @test collect(instr_attrs) == [instr_attr]

            delete!(instr_attrs, instr_attr)
            @test length(instr_attrs) == 0
        end

        if LLVM.version() >= v"19"
            let attr = ConstantRangeAttribute("range", 32, UInt64[0], UInt64[100])
                @test attr isa ConstantRangeAttribute
                @test attr.kind == :range
                push!(fn.return_attributes, attr)
                collected = collect(fn.return_attributes)
                @test any(a -> a isa ConstantRangeAttribute, collected)
                delete!(fn.return_attributes, attr)
            end
            # the bounds need as many words as the width requires
            @test_throws ArgumentError ConstantRangeAttribute("range", 32, UInt64[], UInt64[])
            @test_throws ArgumentError ConstantRangeAttribute("range", 128, UInt64[0], UInt64[1])
            @test_throws ArgumentError ConstantRangeAttribute("range", 0, UInt64[], UInt64[])
            # equal bounds only denote the empty range, as the full range is not allowed
            @test_throws ArgumentError ConstantRangeAttribute("range", 32, UInt64[5], UInt64[5])
            @test_throws ArgumentError ConstantRangeAttribute("range", 32, UInt64[typemax(UInt32)],
                                                              UInt64[typemax(UInt32)])
            @test ConstantRangeAttribute("range", 32, UInt64[0], UInt64[0]) isa
                  ConstantRangeAttribute
            @test ConstantRangeAttribute("range", 128, UInt64[0, 0], UInt64[1, 0]) isa
                  ConstantRangeAttribute

            # creating and reading back a range attribute as a ConstantRange
            let r = ConstantRange(64, 0, 1 << 32)
                attr = ConstantRangeAttribute(:range, r)
                @test attr.value == r
                @test ConstantRangeAttribute("range", 32, UInt64[0], UInt64[100]).value ==
                      ConstantRange(32, 0, 100)
                @test ConstantRangeAttribute("range", 128, UInt64[0, 0], UInt64[1, 1]).value ==
                      ConstantRange(128, 0, UInt128(1) << 64 | 1)
                @test ConstantRangeAttribute("range", 192, UInt64[1, 2, 3], UInt64[4, 5, 6]).value ==
                      ConstantRange(192,
                                    big(1) | (big(2) << 64) | (big(3) << 128),
                                    big(4) | (big(5) << 64) | (big(6) << 128))
                @test sprint(show, attr) ==
                      "ConstantRangeAttribute(:range, ConstantRange(64, 0, 4294967296))"
                @test_throws ArgumentError ConstantRangeAttribute(:range, ConstantRange(64))
            end
        end
    end

    for i in 1:length(fn.parameters)
        let attrs = fn.parameter_attributes[i]
            @test eltype(attrs) == Attribute
            @test length(attrs) == 0
        end
    end
    for i in 1:length(instr.arguments)
        let attrs = instr.argument_attributes[i]
            @test eltype(attrs) == Attribute
            @test length(attrs) == 0
        end
    end

    let attrs = fn.return_attributes
        @test eltype(attrs) == Attribute
        @test length(attrs) == 0
    end
    let attrs = instr.return_attributes
        @test eltype(attrs) == Attribute
        @test length(attrs) == 0
    end
end

# attributes are looked up by kind: a Symbol for LLVM's kinds, a string for string attributes
@dispose ctx=Context() mod=LLVM.Module("SomeModule") builder=LLVM.IRBuilder() begin
    ft = LLVM.FunctionType(LLVM.VoidType(), [LLVM.PointerType(LLVM.Int8Type())])
    fn = LLVM.Function(mod, "SomeFunction", ft)
    caller = LLVM.Function(mod, "CallSomeFunction", ft)
    position!(builder, LLVM.at_end(LLVM.BasicBlock(caller, "top")))
    instr = call!(builder, ft, fn, LLVM.Value[caller.parameters[1]])

    @test_throws ArgumentError EnumAttribute(:nonexisting)
    @test_throws ArgumentError TypeAttribute("nonexisting", LLVM.Int32Type())
    # kinds need to be used with the right kind of attribute
    @test_throws "use TypeAttribute" EnumAttribute(:sret)
    @test_throws "use EnumAttribute" TypeAttribute(:nounwind, LLVM.Int32Type())
    @test_throws "does not take a value" EnumAttribute(:nounwind, 1)
    @test EnumAttribute(:align, 16).value == 16
    if LLVM.version() < v"16"
        @test_throws "requires a value" EnumAttribute(:align)
    end
    if LLVM.version() >= v"19"
        @test_throws "use ConstantRangeAttribute" EnumAttribute(:range)
        @test_throws "use EnumAttribute" ConstantRangeAttribute(:nounwind, 32, UInt64[0],
                                                                UInt64[100])
    end
    @test EnumAttribute("nounwind") == EnumAttribute(:nounwind)
    @test sprint(show, EnumAttribute(:nounwind)) == "EnumAttribute(:nounwind)"
    @test sprint(show, EnumAttribute(:align, 16)) == "EnumAttribute(:align, 16)"
    @test sprint(show, StringAttribute("foo")) == "StringAttribute(\"foo\")"
    @test sprint(show, StringAttribute("foo", "bar")) == "StringAttribute(\"foo\", \"bar\")"

    # every kind of attribute can be looked up by name and ID
    for id in 1:(LLVM.API.LLVMGetLastEnumAttributeKind() - 1)
        name = LLVM.attribute_kind_name(id)
        @test LLVM.attribute_kind_id(name) == id
        @test LLVM.attribute_kind_id(String(name)) == id
        @test LLVM.attribute_kind_category(id) == LLVM.lookup_attribute_kind_category(LLVM.library(), id)
    end
    @test LLVM.attribute_kind_id(:nonexisting) == 0
    @test_throws ErrorException LLVM.attribute_kind_name(0)

    # attributes of a kind only known at run time are converted without dynamic dispatch
    let attrs = LLVM.Attribute[EnumAttribute(:nounwind), StringAttribute("foo"),
                               TypeAttribute(:byval, LLVM.Int32Type())]
        @test all(a -> Base.unsafe_convert(LLVM.API.LLVMAttributeRef, a) === a.ref, attrs)
        nstrings(attrs) = count(a -> Bool(LLVM.API.LLVMIsStringAttribute(a)), attrs)
        @test nstrings(attrs) == 1
        @test @allocated(nstrings(attrs)) == 0
    end

    for (attrs, params) in ((fn.function_attributes, fn.parameter_attributes),
                            (instr.function_attributes, instr.argument_attributes))
        # an enum attribute and a string attribute with the same name are different
        push!(attrs, EnumAttribute(:nounwind))
        @test haskey(attrs, :nounwind)
        @test !haskey(attrs, "nounwind")
        push!(attrs, StringAttribute("nounwind", "foo"))
        @test haskey(attrs, "nounwind")
        @test attrs[:nounwind] == EnumAttribute(:nounwind)
        @test attrs["nounwind"].value == "foo"
        @test EnumAttribute(:nounwind) in attrs
        @test StringAttribute("nounwind", "foo") in attrs
        @test !(StringAttribute("nounwind", "bar") in attrs)
        @test !(EnumAttribute(:noinline) in attrs)

        @test !haskey(attrs, :noinline)
        @test !haskey(attrs, :nonexisting)
        @test_throws KeyError attrs[:noinline]
        @test_throws KeyError attrs["noinline"]
        @test get(attrs, :noinline, nothing) === nothing
        @test get(attrs, :nounwind, nothing) == EnumAttribute(:nounwind)

        # attributes are indexed by their kind
        for attr in attrs
            @test attrs[attr.kind] == attr
        end

        # deleting by kind, which does nothing when the attribute is absent
        @test delete!(attrs, :nounwind) === attrs
        @test !haskey(attrs, :nounwind)
        @test haskey(attrs, "nounwind")
        delete!(attrs, "nounwind")
        @test isempty(collect(attrs))
        delete!(attrs, :noinline)
        delete!(attrs, :nonexisting)
        delete!(attrs, "nonexisting")

        # attributes with a value
        push!(params[1], EnumAttribute(:align, 16))
        push!(params[1], TypeAttribute(:byval, LLVM.Int32Type()))
        @test params[1][:align].value == 16
        @test params[1][:byval].value == LLVM.Int32Type()
        delete!(params[1], :byval)
        @test [attr.kind for attr in params[1]] == [:align]
    end
end

# memory effects
let
    locations = LLVM.memory_locations()
    @test :argmem in locations && :inaccessiblemem in locations && :other in locations
    @test (:errnomem in locations) == (LLVM.version() >= v"21")

    # construction and querying
    let effects = MemoryEffects(:read; argmem=:readwrite)
        @test effects[:argmem] == :readwrite
        @test effects[:inaccessiblemem] == :read
        @test effects[:other] == :read
        @test effects.access == :readwrite
    end
    @test MemoryEffects() == MemoryEffects(:none)
    @test all(loc -> MemoryEffects(:write)[loc] == :write, locations)
    @test MemoryEffects(:none).access == :none
    @test MemoryEffects(argmem=:read, inaccessiblemem=:write).access == :readwrite
    @test MemoryEffects(argmem=:read) | MemoryEffects(argmem=:write, other=:read) ==
          MemoryEffects(argmem=:readwrite, other=:read)
    @test MemoryEffects(:read) & MemoryEffects(argmem=:readwrite) == MemoryEffects(argmem=:read)
    @test_throws ArgumentError MemoryEffects(:everything)
    @test_throws ArgumentError MemoryEffects(:everything; (loc => :none for loc in locations)...)
    @test_throws ArgumentError MemoryEffects(argmem=:everything)
    @test_throws ArgumentError MemoryEffects(globalmem=:read)
    @test_throws ArgumentError MemoryEffects(:read)[:globalmem]
    if LLVM.version() < v"21"
        # locations of later LLVM versions are rejected, not approximated
        @test_throws ArgumentError MemoryEffects(errnomem=:read)
        @test_throws ArgumentError MemoryEffects(:read)[:errnomem]
    end

    # printing, mirroring LLVM's syntax
    @test repr(MemoryEffects(:none)) == "MemoryEffects(:none)"
    @test repr(MemoryEffects(:readwrite)) == "MemoryEffects(:readwrite)"
    @test repr(MemoryEffects(argmem=:read)) == "MemoryEffects(argmem=:read)"
    @test repr(MemoryEffects(argmem=:read, inaccessiblemem=:write)) ==
          "MemoryEffects(argmem=:read, inaccessiblemem=:write)"
    @test repr(MemoryEffects(:read; argmem=:none)) == "MemoryEffects(:read; argmem=:none)"
    for effects in (MemoryEffects(:read; argmem=:none), MemoryEffects(inaccessiblemem=:write))
        @test eval(Meta.parse(repr(effects))) == effects
    end
end
if LLVM.version() >= v"16"
    locations = LLVM.memory_locations()

    # compare against LLVM's textual representation, which catches encoding changes
    ir_kinds = Dict(:none => "none", :read => "read", :write => "write",
                    :readwrite => "readwrite")
    others = filter(!=(:other), locations)
    cases = Pair{String,MemoryEffects}[
        "memory(none)" => MemoryEffects(:none),
        "memory(readwrite)" => MemoryEffects(:readwrite),
        "memory(read, argmem: readwrite)" => MemoryEffects(:read; argmem=:readwrite),
        # only `other`
        "memory(write, $(join(("$loc: none" for loc in others), ", ")))" =>
            MemoryEffects(other=:write)
    ]
    # every other location on its own
    for loc in others, kind in (:read, :write)
        push!(cases, "memory($loc: $(ir_kinds[kind]))" => MemoryEffects(; loc => kind))
    end
    @dispose ctx=Context() begin
        ir = join(("declare void @f$i() $str" for (i, (str, _)) in enumerate(cases)), "\n")
        mod = parse(LLVM.Module, ir)
        for (i, (str, effects)) in enumerate(cases)
            f = mod.functions["f$i"]
            @test f.memory_effects == effects
            @test MemoryEffects(only(collect(f.function_attributes))) == effects

            # the attribute we create is printed like the one LLVM parsed
            g = LLVM.Function(mod, "g$i", f.function_type)
            g.memory_effects = effects
            if LLVM.version() >= v"23"
                str = replace(str, "target_mem0: none, target_mem1: none" => "target_mem: none")
            end
            @test occursin(str, string(g))
        end
        @test verify(mod) === nothing
        dispose(mod)
    end

    # functions and call sites
    @dispose ctx=Context() mod=LLVM.Module("SomeModule") builder=IRBuilder() begin
        ft = LLVM.FunctionType(LLVM.VoidType(), [LLVM.Int32Type()])
        fn = LLVM.Function(mod, "SomeFunction", ft)
        @test fn.memory_effects == MemoryEffects(:readwrite)

        fn.memory_effects = MemoryEffects(:read)
        @test fn.memory_effects == MemoryEffects(:read)
        # setting the memory effects again replaces the attribute
        fn.memory_effects = MemoryEffects(argmem=:read)
        @test fn.memory_effects == MemoryEffects(argmem=:read)
        @test length(fn.function_attributes) == 1

        # the property is a view of the function's memory effects
        effects = fn.memory_effects
        @test effects isa FunctionMemoryEffects
        @test MemoryEffects(effects) isa MemoryEffects
        @test MemoryEffects(effects) == effects == MemoryEffects(argmem=:read)
        @test hash(effects) == hash(MemoryEffects(argmem=:read))
        @test effects[:argmem] == :read && effects[:other] == :none
        @test effects.access == :read
        @test repr(effects) == "MemoryEffects(argmem=:read)"
        @test effects | MemoryEffects(other=:write) ==
              MemoryEffects(argmem=:read, other=:write)
        @test effects & MemoryEffects(:write) == MemoryEffects(:none)
        value = MemoryEffects(effects)

        # ... which can be modified in place
        effects[:inaccessiblemem] = :write
        @test fn.memory_effects == MemoryEffects(argmem=:read, inaccessiblemem=:write)
        @test effects.access == :readwrite
        @test occursin("memory(argmem: read, inaccessiblemem: write)", string(fn))
        @test value == MemoryEffects(argmem=:read)  # values don't change
        @test length(fn.function_attributes) == 1
        fn.memory_effects[:argmem] = :none
        @test fn.memory_effects == MemoryEffects(inaccessiblemem=:write)
        @test_throws ArgumentError effects[:globalmem] = :read
        @test_throws ArgumentError effects[:argmem] = :everything

        # ... or replaced wholesale, also with the effects of another function
        other = LLVM.Function(mod, "OtherFunction", ft)
        other.memory_effects[:other] = :read   # starts from `readwrite`
        @test other.memory_effects == MemoryEffects(:readwrite; other=:read)
        other.memory_effects = fn.memory_effects
        @test other.memory_effects == MemoryEffects(inaccessiblemem=:write)
        fn.memory_effects = MemoryEffects(argmem=:read)
        @test other.memory_effects == MemoryEffects(inaccessiblemem=:write)

        attr = EnumAttribute(MemoryEffects(:none))
        @test MemoryEffects(attr) == MemoryEffects(:none)
        @test_throws ArgumentError MemoryEffects(EnumAttribute("nounwind"))
        @test MemoryEffects(fn.function_attributes) == MemoryEffects(argmem=:read)
        @test_throws ArgumentError MemoryEffects(fn.parameter_attributes[1])
        @test_throws ArgumentError MemoryEffects(fn.return_attributes)

        caller = LLVM.Function(mod, "SomeCaller", ft)
        position!(builder, LLVM.at_end(BasicBlock(caller, "entry")))
        call = call!(builder, ft, fn, [caller.parameters[1]])
        ret!(builder)

        # only the attributes of the call site are considered
        @test MemoryEffects(call.function_attributes) == MemoryEffects(:readwrite)
        push!(call.function_attributes, EnumAttribute(MemoryEffects(:read)))
        push!(call.function_attributes, EnumAttribute(MemoryEffects(:none)))
        @test MemoryEffects(call.function_attributes) == MemoryEffects(:none)
        @test length(call.function_attributes) == 1
        @test occursin("memory(none)", string(mod))     # nothing else has these effects
        @test_throws ArgumentError MemoryEffects(call.argument_attributes[1])

        # which are available as a view too
        @test call.memory_effects isa FunctionMemoryEffects
        @test call.memory_effects == MemoryEffects(:none)
        call.memory_effects[:argmem] = :read
        @test call.memory_effects == MemoryEffects(argmem=:read)
        @test length(call.function_attributes) == 1
        call.memory_effects = fn.memory_effects
        @test call.memory_effects == MemoryEffects(argmem=:read)
        fn.memory_effects = MemoryEffects(:none)
        @test call.memory_effects == MemoryEffects(argmem=:read)
        @test occursin("call void @SomeFunction(i32 %0) #", string(call))

        @test verify(mod) === nothing
    end

    # attributes for any version of LLVM
    @dispose ctx=Context() begin
        attrs = LLVM.memory_attributes(MemoryEffects(argmem=:read))
        @test length(attrs) == 1
        @test MemoryEffects(only(attrs)) == MemoryEffects(argmem=:read)
    end
else
    # LLVM 15 has no memory attribute, so the attributes that it replaced are used
    @test_throws ArgumentError EnumAttribute(MemoryEffects(:read))
    @dispose ctx=Context() begin
        kinds(effects) = sort!([attr.kind for attr in LLVM.memory_attributes(effects)])
        @test kinds(MemoryEffects(argmem=:read)) == [:argmemonly, :readonly]
        @test kinds(MemoryEffects(:none)) == [:readnone]
        @test isempty(LLVM.memory_attributes(MemoryEffects(:readwrite)))
        @test_throws ArgumentError LLVM.memory_attributes(MemoryEffects(argmem=:read,
                                                                        other=:write))
    end
    ir = """
        declare void @none() readnone
        declare void @read() readonly
        declare void @argread() argmemonly readonly
        declare void @inacc() inaccessiblememonly
        declare void @both() inaccessiblemem_or_argmemonly writeonly
        declare void @rw()"""
    @dispose ctx=Context() begin
        mod = parse(LLVM.Module, ir)
        effects_of(name) = mod.functions[name].memory_effects
        @test effects_of("none") == MemoryEffects(:none)
        @test effects_of("read") == MemoryEffects(:read)
        @test effects_of("argread") == MemoryEffects(argmem=:read)
        @test effects_of("inacc") == MemoryEffects(inaccessiblemem=:readwrite)
        @test effects_of("both") == MemoryEffects(argmem=:write, inaccessiblemem=:write)
        @test effects_of("rw") == MemoryEffects(:readwrite)
        dispose(mod)
    end

    @dispose ctx=Context() mod=LLVM.Module("SomeModule") builder=IRBuilder() begin
        ft = LLVM.FunctionType(LLVM.VoidType(), [LLVM.PointerType(LLVM.Int8Type())])
        fn = LLVM.Function(mod, "SomeFunction", ft)
        push!(fn.parameter_attributes[1], EnumAttribute(:readonly))
        push!(fn.function_attributes, EnumAttribute(:nounwind))
        kinds() = sort!([attr.kind for attr in fn.function_attributes])
        for (effects, attrs) in [
                MemoryEffects(:none) => [:readnone],
                MemoryEffects(:read) => [:readonly],
                MemoryEffects(:write) => [:writeonly],
                MemoryEffects(:readwrite) => Symbol[],
                MemoryEffects(argmem=:read) => [:argmemonly, :readonly],
                MemoryEffects(inaccessiblemem=:readwrite) => [:inaccessiblememonly],
                MemoryEffects(argmem=:write, inaccessiblemem=:write) =>
                    [:inaccessiblemem_or_argmemonly, :writeonly]]
            fn.memory_effects = effects
            @test fn.memory_effects == effects
            # the attributes of other effects are removed, and others are untouched
            @test kinds() == sort!([attrs; :nounwind])
        end

        # effects that can't be represented are rejected, without changing anything
        fn.memory_effects = MemoryEffects(argmem=:read)
        for effects in (MemoryEffects(argmem=:read, inaccessiblemem=:write),
                        MemoryEffects(:read; argmem=:none), MemoryEffects(other=:read))
            @test_throws ArgumentError fn.memory_effects = effects
            @test fn.memory_effects == MemoryEffects(argmem=:read)
        end

        # updating a single location works the same
        fn.memory_effects[:inaccessiblemem] = :read
        @test fn.memory_effects == MemoryEffects(argmem=:read, inaccessiblemem=:read)
        @test_throws ArgumentError fn.memory_effects[:argmem] = :write
        @test fn.memory_effects == MemoryEffects(argmem=:read, inaccessiblemem=:read)
        @test haskey(fn.parameter_attributes[1], :readonly)

        # call sites
        caller = LLVM.Function(mod, "SomeCaller", ft)
        position!(builder, LLVM.at_end(BasicBlock(caller, "entry")))
        call = call!(builder, ft, fn, [caller.parameters[1]])
        ret!(builder)
        @test call.memory_effects == MemoryEffects(:readwrite)
        call.memory_effects = MemoryEffects(:none)
        @test call.memory_effects == MemoryEffects(:none)
        @test haskey(call.function_attributes, :readnone)
        @test fn.memory_effects == MemoryEffects(argmem=:read, inaccessiblemem=:read)
        @test verify(mod) === nothing
    end
end

# capture information
let
    # construction and querying
    @test CaptureInfo() == CaptureInfo(:none)
    @test CaptureInfo(:none)[:other] == CaptureInfo(:none)[:ret] == ()
    @test CaptureInfo(:all)[:other] == CaptureInfo(:all)[:ret] == (:address, :provenance)
    @test CaptureInfo(:all) == CaptureInfo(:address, :provenance)
    # components that imply others
    @test CaptureInfo(:address)[:other] == (:address,)
    @test CaptureInfo(:address_is_null, :address) == CaptureInfo(:address)
    @test CaptureInfo(:read_provenance, :provenance) == CaptureInfo(:provenance)
    @test CaptureInfo(:read_provenance, :address_is_null)[:ret] ==
          (:address_is_null, :read_provenance)
    let info = CaptureInfo(:none; ret=:all)
        @test info[:other] == ()
        @test info[:ret] == (:address, :provenance)
    end
    @test CaptureInfo(:address; ret=[:address, :provenance]) == CaptureInfo(:address; ret=:all)
    @test CaptureInfo(:address; ret=()) == CaptureInfo(:address; ret=:none)
    @test CaptureInfo(:address) | CaptureInfo(:none; ret=:provenance) ==
          CaptureInfo(:address; ret=(:address, :provenance))
    @test CaptureInfo(:all) & CaptureInfo(:read_provenance; ret=:none) ==
          CaptureInfo(:read_provenance; ret=:none)
    @test_throws ArgumentError CaptureInfo(:everything)
    @test_throws ArgumentError CaptureInfo(:none; ret=:everything)
    @test_throws ArgumentError CaptureInfo(:none)[:arg]

    # printing, mirroring LLVM's syntax
    @test repr(CaptureInfo(:none)) == "CaptureInfo(:none)"
    @test repr(CaptureInfo(:all)) == "CaptureInfo(:address, :provenance)"
    @test repr(CaptureInfo(:none; ret=:address)) == "CaptureInfo(:none; ret=:address)"
    @test repr(CaptureInfo(:address; ret=:none)) == "CaptureInfo(:address; ret=:none)"
    @test repr(CaptureInfo(:address_is_null; ret=:all)) ==
          "CaptureInfo(:address_is_null; ret=(:address, :provenance))"
    for info in (CaptureInfo(:none), CaptureInfo(:address, :read_provenance),
                 CaptureInfo(:none; ret=:all), CaptureInfo(:address_is_null; ret=:all))
        @test eval(Meta.parse(repr(info))) == info
    end
end
@dispose ctx=Context() mod=LLVM.Module("SomeModule") builder=IRBuilder() begin
    # marking a parameter as not captured works on any version of LLVM
    ft = LLVM.FunctionType(LLVM.VoidType(), [LLVM.PointerType(LLVM.Int8Type())])
    fn = LLVM.Function(mod, "SomeFunction", ft)
    @test CaptureInfo(fn.parameter_attributes[1]) == CaptureInfo(:all)
    @test !does_not_capture(fn.parameters[1])
    attr = EnumAttribute(CaptureInfo(:none))
    @test attr.kind == (LLVM.version() >= v"21" ? :captures : :nocapture)
    @test CaptureInfo(attr) == CaptureInfo(:none)
    push!(fn.parameter_attributes[1], attr)
    @test does_not_capture(fn.parameters[1])
    @test CaptureInfo(fn.parameter_attributes[1]) == CaptureInfo(:none)
    @test occursin(LLVM.version() >= v"21" ? "captures(none)" : "nocapture", string(fn))
    @test_throws ArgumentError CaptureInfo(EnumAttribute(:nounwind))
    @test_throws ArgumentError CaptureInfo(fn.function_attributes)
    @test_throws ArgumentError CaptureInfo(fn.return_attributes)

    # call sites, where only the attributes of the call site are considered
    caller = LLVM.Function(mod, "SomeCaller", ft)
    position!(builder, LLVM.at_end(BasicBlock(caller, "entry")))
    call = call!(builder, ft, fn, [caller.parameters[1]])
    ret!(builder)
    @test does_not_capture(call, 1)
    @test CaptureInfo(call.argument_attributes[1]) == CaptureInfo(:all)
    push!(call.argument_attributes[1], EnumAttribute(CaptureInfo(:none)))
    @test CaptureInfo(call.argument_attributes[1]) == CaptureInfo(:none)
    @test_throws ArgumentError CaptureInfo(call.function_attributes)
    @test verify(mod) === nothing

    if LLVM.version() >= v"21"
        # adding other capture information replaces the attribute
        push!(fn.parameter_attributes[1], EnumAttribute(CaptureInfo(:address)))
        @test length(fn.parameter_attributes[1]) == 1
        @test CaptureInfo(fn.parameter_attributes[1]) == CaptureInfo(:address)
        @test !does_not_capture(fn.parameters[1])
    else
        # only `nocapture` can be represented
        @test_throws ArgumentError EnumAttribute(CaptureInfo(:address))
        @test_throws ArgumentError EnumAttribute(CaptureInfo(:all))
        @test_throws ArgumentError EnumAttribute(CaptureInfo(:none; ret=:all))
    end
end
if LLVM.version() >= v"20"
    # compare against LLVM's textual representation, which catches encoding changes. LLVM
    # 20 already parses the `captures` attribute, but doesn't use it yet.
    cases = [
        "captures(none)" => CaptureInfo(:none),
        "captures(address)" => CaptureInfo(:address),
        "captures(address_is_null)" => CaptureInfo(:address_is_null),
        "captures(read_provenance)" => CaptureInfo(:read_provenance),
        "captures(provenance)" => CaptureInfo(:provenance),
        "captures(address_is_null, read_provenance)" =>
            CaptureInfo(:address_is_null, :read_provenance),
        "captures(address, provenance)" => CaptureInfo(:all),
        "captures(ret: address, provenance)" => CaptureInfo(:none; ret=:all),
        "captures(address_is_null, ret: address, provenance)" =>
            CaptureInfo(:address_is_null; ret=:all),
        "captures(address, ret: none)" => CaptureInfo(:address; ret=:none),
    ]
    @dispose ctx=Context() begin
        ir = join(("declare void @f$i(ptr $str)" for (i, (str, _)) in enumerate(cases)),
                  "\n")
        mod = parse(LLVM.Module, ir)
        for (i, (str, info)) in enumerate(cases)
            f = mod.functions["f$i"]
            @test CaptureInfo(f.parameter_attributes[1]) == info
            @test CaptureInfo(only(collect(f.parameter_attributes[1]))) == info

            # the attribute we create is printed like the one LLVM parsed
            if LLVM.version() >= v"21"
                g = LLVM.Function(mod, "g$i", f.function_type)
                push!(g.parameter_attributes[1], EnumAttribute(info))
                @test occursin("ptr $str", string(g))
            end
        end
        @test verify(mod) === nothing
        dispose(mod)
    end
end

# parameter iteration
@dispose ctx=Context() mod=LLVM.Module("SomeModule") begin
    ft = LLVM.FunctionType(LLVM.VoidType(), [LLVM.Int32Type()])
    fn = LLVM.Function(mod, "SomeFunction", ft)

    let params = fn.parameters
        @test eltype(params) == LLVM.Argument

        @test length(params) == 1

        intparam = params[1]
        @test first(params) == intparam
        @test last(params) == intparam

        for param in params
            @test param == intparam
        end

        @test collect(params) == [intparam]
    end
end

# basic block iteration
@dispose ctx=Context() mod=LLVM.Module("SomeModule") begin
    ft = LLVM.FunctionType(LLVM.VoidType())
    fn = LLVM.Function(mod, "SomeFunction", ft)
    @test isempty(fn.blocks)

    entrybb = BasicBlock(fn, "SomeBasicBlock")
    @test fn.entry == entrybb
    let bbs = fn.blocks
        @test eltype(bbs) == BasicBlock

        @test !isempty(bbs)
        @test length(bbs) == 1

        @test first(bbs) == entrybb
        @test last(bbs) == entrybb

        for bb in bbs
            @test bb == entrybb
        end

        @test collect(bbs) == [entrybb]
    end

    empty!(fn)
    @test isempty(fn.blocks)
end

# call site iteration
@dispose ctx=Context() mod=parse(LLVM.Module, let typed = supports_typed_pointers()
    personality = typed ? "i32 (...)*" : "ptr"
    ptr = typed ? "i8*" : "ptr"
    """
    declare void @g()
    declare i32 @__gxx_personality_v0(...)

    define void @f(i1 %c) personality $personality @__gxx_personality_v0 {
    entry:
      %x = add i32 1, 2
      call void @g()
      br i1 %c, label %a, label %b
    a:
      invoke void @g() to label %b unwind label %lp
    b:
      call void @g()
      call void @g()
      ret void
    lp:
      %l = landingpad { $ptr, i32 } cleanup
      ret void
    }""" end) begin
    f = mod.functions["f"]
    @test isempty(mod.functions["g"].calls)

    calls = f.calls
    @test eltype(calls) == LLVM.CallBase
    @test Base.IteratorSize(calls) == Base.SizeUnknown()
    found = collect(calls)
    @test map(typeof, found) == [LLVM.CallInst, LLVM.InvokeInst, LLVM.CallInst, LLVM.CallInst]
    @test map(LLVM.parent, found) == [f.entry, f.blocks[2], f.blocks[3], f.blocks[3]]
    @test all(call -> call.called_function == mod.functions["g"], found)

    # the call that was just returned can be erased
    n = 0
    for call in f.calls
        n += 1
        call isa LLVM.CallInst && erase!(call)
    end
    @test n == 4
    @test map(typeof, collect(f.calls)) == [LLVM.InvokeInst]
end

# inline assembly that can jump to a block
@dispose ctx=Context() mod=parse(LLVM.Module, """
    define void @f() {
    entry:
      callbr void asm "", "!i"() to label %a [label %b]
    a:
      ret void
    b:
      ret void
    }""") begin
    call = only(collect(mod.functions["f"].calls))
    @test call isa LLVM.CallBrInst
    @test call.called_function === nothing
end

end


@testset "basic blocks" begin

@dispose ctx=Context() builder=IRBuilder() mod=LLVM.Module("SomeModule") begin
    ft = LLVM.FunctionType(LLVM.VoidType())
    fn = LLVM.Function(mod, "SomeFunction", ft)

    @test_throws BoundsError first(fn.blocks)
    @test_throws BoundsError last(fn.blocks)
    bb2 = BasicBlock(fn, "SomeOtherBasicBlock")
    @test bb2.parent == fn
    @test isempty(bb2.instructions)
    @test isempty(bb2.predecessors)
    @test_throws ArgumentError bb2.successors

    @test_throws BoundsError first(bb2.instructions)
    @test_throws BoundsError last(bb2.instructions)

    bb1 = BasicBlock(LLVM.before(bb2), "SomeBasicBlock")
    @test bb2.parent == fn
    position!(builder, LLVM.at_end(bb1))
    brinst = br!(builder, bb2)
    position!(builder, LLVM.at_end(bb2))
    retinst = ret!(builder)
    @test !isempty(bb2.instructions)
    @test collect(bb2.predecessors) == [bb1]
    @test collect(bb1.successors) == [bb2]

    @test bb1.terminator == brinst
    @test bb2.terminator == retinst

    @test bb1.prev === nothing
    @test bb1.next == bb2
    @test bb2.prev == bb1
    @test bb2.next === nothing

    bb3 = BasicBlock("YetAnotherBasicBlock")
    @test bb3.parent == nothing
    @test bb3.terminator == nothing
    move!(bb3, LLVM.at_end(fn))
    @test bb3.parent == fn
    remove!(bb3)
    @test bb3.parent == nothing
    # blocks that aren't part of a function can be erased
    erase!(bb3)

    # instruction iteration
    let insts = bb1.instructions
        @test eltype(insts) == Instruction

        @test first(insts) == brinst
        @test last(insts) == brinst

        for inst in insts
            @test inst == brinst
        end

        @test collect(insts) == [brinst]
    end

    erase!(brinst)    # we'll be deleting bb2, so remove uses of it

    # basic block iteration
    let bbs = fn.blocks
        @test collect(bbs) == [bb1, bb2]

        @test first(bbs) == bb1
        @test last(bbs) == bb2

        @test move!(bb2, LLVM.before(bb1)) === bb2
        @test collect(bbs) == [bb2, bb1]

        move!(bb2, LLVM.after(bb1))
        @test collect(bbs) == [bb1, bb2]

        @test bb1 in bbs
        @test bb2 in bbs
        remove!(bb1)
        erase!(bb2)
        @test isempty(bbs)
    end
end

end


@testset "instructions" begin

@dispose ctx=Context() builder=IRBuilder() mod=LLVM.Module("SomeModule") begin
    ft = LLVM.FunctionType(LLVM.VoidType())
    fn = LLVM.Function(mod, "SomeFunction", ft)
    @test isempty(fn.parameters)

    ft = LLVM.FunctionType(LLVM.VoidType(), [LLVM.Int1Type(), LLVM.Int1Type()])
    fn = LLVM.Function(mod, "SomeOtherFunction", ft)
    @test !isempty(fn.parameters)

    bb1 = BasicBlock(fn, "entry")
    bb2 = BasicBlock(fn, "then")
    bb3 = BasicBlock(fn, "else")

    position!(builder, LLVM.at_end(bb1))
    addinst = add!(builder, fn.parameters[1], fn.parameters[2])
    brinst = br!(builder, fn.parameters[1], bb2, bb3)
    @test brinst.opcode == (LLVM.version() >= v"23" ? LLVM.Opcode.CondBr : LLVM.Opcode.Br)
    @test LLVM.Value(brinst.ref) isa LLVM.BrInst

    @test addinst.prev === nothing
    @test addinst.next == brinst
    @test brinst.prev == addinst
    @test brinst.next === nothing

    # walking the IR doesn't dispatch dynamically, only allocating a box for every value
    # whose concrete type is determined at run time
    let walk(bb) = (n = 0; for inst in bb.instructions, op in inst.operands
                               n += op isa LLVM.Argument
                           end; n)
        @test walk(bb1) == 3
        nvals = sum(inst -> 1 + length(inst.operands), bb1.instructions)
        @test @allocated(walk(bb1)) <= 4 * sizeof(Int) * nvals
    end

    position!(builder, LLVM.at_end(bb2))
    retinst = ret!(builder)

    position!(builder, LLVM.at_end(bb3))
    retinst = ret!(builder)

    # terminators

    @test isterminator(brinst)
    @test isconditional(brinst)
    @test brinst.condition == fn.parameters[1]
    brinst.condition = fn.parameters[2]
    @test brinst.condition == fn.parameters[2]
    @test retinst.parent !== nothing
    @dispose othermod=LLVM.Module("unconditional") otherbuilder=IRBuilder() begin
        otherfn = LLVM.Function(othermod, "loop", LLVM.FunctionType(LLVM.VoidType()))
        otherbb = BasicBlock(otherfn, "entry")
        position!(otherbuilder, LLVM.at_end(otherbb))
        unconditional = br!(otherbuilder, otherbb)
        @test unconditional.opcode == (LLVM.version() >= v"23" ? LLVM.Opcode.UncondBr : LLVM.Opcode.Br)
        @test LLVM.Value(unconditional.ref) isa LLVM.BrInst
        @test !isconditional(unconditional)
        @test unconditional.condition === nothing
        @test_throws ArgumentError (unconditional.condition = fn.parameters[1])
    end

    let succ = bb1.terminator.successors
        @test eltype(succ) == BasicBlock

        @test length(succ) == 2

        @test succ[1] == bb2
        @test succ[2] == bb3
        @test_throws BoundsError succ[3]

        @test collect(succ) == [bb2, bb3]
        @test first(succ) == bb2
        @test last(succ) == bb3

        i = 1
        for bb in succ
            @test 1 <= i <= 2
            if i == 1
                @test bb == bb2
            elseif i == 2
                @test bb == bb3
            end
            i += 1
        end

        succ[2] = bb3
        @test succ[2] == bb3
    end

    # general stuff

    @test brinst.parent == bb1

    # metadata
    mdval = MDNode([MDString("whatever")])
    let md = brinst.metadata
        @test keytype(md) == LLVM.MDKind
        @test valtype(md) == Metadata

        @test isempty(md)
        @test !haskey(md, "test")

        md["test"] = mdval
        @test md["test"] == mdval

        @test !isempty(md)
        @test haskey(md, "test")

        @test !haskey(md, "tbaa")
        @test_throws KeyError md["tbaa"]

        delete!(md, "test")

        @test isempty(md)
        @test !haskey(md, "test")
    end

    @test retinst in bb3.instructions
    remove!(retinst)
    @test !(retinst in bb3.instructions)
    @test retinst.opcode == LLVM.API.LLVMRet   # make sure retinst is still alive

    @test brinst in bb1.instructions
    erase!(brinst)
    @test !(brinst in bb1.instructions)
end

# new freeze instruction (used in 1.7 with JuliaLang/julia#38977)
@dispose ctx=Context() begin
    mod = parse(LLVM.Module,  """
        define i64 @julia_f_246(i64 %0) {
        top:
            %1 = freeze i64 undef
            ret i64 %1
        }""")
    f = first(mod.functions)
    bb = first(f.blocks)
    inst = first(bb.instructions)
    @test inst isa LLVM.FreezeInst
    dispose(mod)
end

end


@testset "collection views" begin

# views implement the traits of Julia's collection interfaces on their type
@dispose ctx=Context() mod=LLVM.Module("SomeModule") builder=IRBuilder() begin
    ft = LLVM.FunctionType(LLVM.Int32Type(), [LLVM.Int32Type()])
    f = LLVM.Function(mod, "f", ft)
    bb = BasicBlock(f, "entry")
    position!(builder, LLVM.at_end(bb))
    x = f.parameters[1]
    call = call!(builder, ft, f, [x])
    ret!(builder, call)

    for view in (f.parameters, f.blocks, f.parameter_attributes, call.operands,
                 call.arguments, call.argument_attributes, call.operand_bundles,
                 bb.terminator.successors, ft.parameters)
        T = typeof(view)
        @test IndexStyle(T) == IndexLinear()
        @test size(view) isa Tuple{Int}
        @test eltype(T) != Any
    end
    for view in (mod.functions, mod.globals, bb.instructions, x.uses, x.users,
                 f.function_attributes)
        @test eltype(typeof(view)) != Any
    end
end

# the operands of a metadata node are a mutable view
@dispose ctx=Context() begin
    a, b = MDString("a"), MDString("b")
    node = MDNode([a, nothing])
    ops = node.operands
    @test ops == [a, nothing]
    @test ops[2] === nothing
    @test_throws BoundsError ops[3]

    ops[2] = b
    @test node.operands == [a, b]
    ops[1] = nothing
    @test ops[1] === nothing
    @test collect(ops) == [nothing, b]
    @test_throws BoundsError ops[3] = a

    # LLVM keeps uniqued nodes unique, so a node that becomes identical to another one is
    # made distinct
    existing = MDNode([a])
    other = MDNode([b])
    other.operands[1] = a
    @test other.operands == [a]
    @test other != existing
    @test occursin("distinct", string(other))
end

# the parameters of a function type are a read-only view
@dispose ctx=Context() begin
    ft = LLVM.FunctionType(LLVM.VoidType(), [LLVM.Int32Type(), LLVM.Int64Type()])
    params = ft.parameters
    @test params == [LLVM.Int32Type(), LLVM.Int64Type()]
    @test params[2] == LLVM.Int64Type()
    @test length(params) == 2
    @test_throws BoundsError params[3]
    @test_throws CanonicalIndexError params[1] = LLVM.Int8Type()
    @test collect(params) isa Vector{LLVMType}
    @test isempty(LLVM.FunctionType(LLVM.VoidType()).parameters)

    # views can be used to construct new objects
    @test LLVM.FunctionType(LLVM.VoidType(), params) == ft
    @test LLVM.StructType(params).elements == params
    node = MDNode([MDString("a"), nothing])
    @test MDNode(node.operands) == node
end

@dispose ctx=Context() builder=IRBuilder() mod=LLVM.Module("SomeModule") begin
    ft = LLVM.FunctionType(LLVM.VoidType(), [LLVM.Int32Type(), LLVM.Int32Type()])
    fn = LLVM.Function(mod, "SomeFunction", ft)
    x, y = fn.parameters

    # the blocks of a function reflect blocks that are added or removed later
    bbs = fn.blocks
    @test isempty(bbs)
    entry = BasicBlock(fn, "entry")
    exit = BasicBlock(fn, "exit")
    @test bbs[2] == exit
    middle = BasicBlock(LLVM.before(exit), "middle")
    @test bbs == [entry, middle, exit]
    @test bbs[2] == middle
    @test bbs[3] == exit
    @test_throws BoundsError bbs[4]
    @test_throws CanonicalIndexError bbs[1] = exit
    erase!(middle)
    @test bbs[2] == exit
    @test length(bbs) == 2
    @test_throws BoundsError bbs[3]

    # the predecessors of a block are a read-only view, derived from its uses
    preds = exit.predecessors
    @test isempty(preds)
    position!(builder, LLVM.at_end(entry))
    call = call!(builder, ft, fn, [x, y])
    br = br!(builder, exit)
    @test collect(preds) == [entry]
    @test length(preds) == 1
    @test_throws MethodError push!(preds, entry)
    position!(builder, LLVM.at_end(exit))
    ret!(builder)

    # the arguments of a call are a mutable view of its operands
    args = call.arguments
    @test args == [x, y]
    args[1] = y
    @test call.operands[1] == y
    @test call.arguments == [y, y]
    @test call!(builder, ft, fn, args).arguments == [y, y]
    @test_throws BoundsError args[3]
    @test_throws BoundsError args[3] = x

    # the operands of instructions can be replaced, but not those of constants
    call.operands[2] = x
    @test replace!(call.operands, x => y) == call.operands
    @test call.arguments == [y, y]
    ce = const_inttoptr(ConstantInt(Int64(42)), LLVM.PointerType(LLVM.Int32Type()))
    @test_throws ArgumentError ce.operands[1] = ConstantInt(Int64(0))

    # the successors of a terminator are a mutable view
    succs = br.successors
    @test succs == [exit]
    @test_throws BoundsError succs[2] = entry

    erase!(br)
    @test isempty(preds)

    # attribute sets can be iterated and appended to
    attrs = fn.function_attributes
    append!(attrs, [EnumAttribute("nounwind"), StringAttribute("foo", "bar")])
    @test length(attrs) == 2
    @test Set(attr.kind for attr in attrs) == Set([:nounwind, "foo"])
    call_attrs = call.function_attributes
    append!(call_attrs, [EnumAttribute("nounwind")])
    @test [attr.kind for attr in call_attrs] == [:nounwind]
end

# the elements of a structure type are a read-only view
@dispose ctx=Context() begin
    st = LLVM.StructType("SomeStruct")
    elems = st.elements
    @test isempty(elems)
    elements!(st, [LLVM.Int32Type(), LLVM.Int8Type()]; packed=true)
    @test elems == [LLVM.Int32Type(), LLVM.Int8Type()]
    @test elems[2] == LLVM.Int8Type()
    @test ispacked(st)
    @test_throws BoundsError elems[3]
    @test_throws CanonicalIndexError elems[1] = LLVM.Int64Type()
    @test ctx.types["SomeStruct"] == st
    @test get(ctx.types, "SomeStruct", nothing) == st
    @test get(ctx.types, "OtherStruct", nothing) === nothing
    @test !(ctx.types isa AbstractDict)
end

# objects in a list can navigate to their siblings
@dispose ctx=Context() builder=IRBuilder() mod=LLVM.Module("SomeModule") begin
    a = GlobalVariable(mod, LLVM.Int32Type(), "a")
    b = GlobalVariable(mod, LLVM.Int32Type(), "b")
    @test a.prev === nothing
    @test a.next == b
    @test b.prev == a
    @test b.next === nothing
    @test_throws "read-only" a.next = b

    ft = LLVM.FunctionType(LLVM.VoidType(), [LLVM.Int32Type(), LLVM.Int32Type()])
    fn = LLVM.Function(mod, "SomeFunction", ft)
    x, y = fn.parameters
    @test x.prev === nothing
    @test x.next == y
    @test y.prev == x
    @test y.next === nothing

    foo, bar = get!(mod.metadata, "foo"), get!(mod.metadata, "bar")
    @test foo.prev === nothing
    @test foo.next == bar
    @test bar.prev == foo
    @test bar.next === nothing

    # objects that are not part of a list have no siblings
    position!(builder, LLVM.at_end(BasicBlock(fn, "entry")))
    inst = ret!(builder)
    remove!(inst)
    @test inst.next === nothing
    @test inst.prev === nothing
    bb = BasicBlock("detached")
    @test bb.next === nothing
    @test bb.prev === nothing

    # only objects in a list have siblings
    @test !hasproperty(ConstantInt(Int32(1)), :next)
    @test !hasproperty(ft, :next)
end

# replacing operands only sets the ones that change, keeping the order of the other uses
@dispose ctx=Context() begin
    mod = parse(LLVM.Module, """
        define i64 @f(i64 %x, i64 %y, i64 %z) {
          %a = add i64 %x, %y
          %b = add i64 %x, %z
          ret i64 %b
        }""")
    x, y, z = mod.functions["f"].parameters
    a, b, _ = mod.functions["f"].entry.instructions
    order = collect(x.users)
    @test order == [b, a]
    @test replace!(a.operands, y => z) == a.operands
    @test a.operands == [x, z]
    @test collect(x.users) == order
    @test replace!(op -> op == z ? y : op, a.operands) == a.operands
    @test a.operands == [x, y]
    @test collect(x.users) == order
    # `count` limits the number of operands that are replaced
    @test replace!(a.operands, x => z, y => z; count=1) == a.operands
    @test a.operands == [z, y]
    dispose(mod)
end

# module flags with the behaviors that the C API lacks
@dispose ctx=Context() begin
    mod = parse(LLVM.Module, """
        !llvm.module.flags = !{!0, !1}
        !0 = !{i32 7, !"max", i32 1}
        !1 = !{i32 8, !"min", i32 2}
        """)
    flags = mod.flags
    one, two = Metadata(ConstantInt(Int32(1))), Metadata(ConstantInt(Int32(2)))
    @test collect(flags) == ["max" => one, "min" => two]
    @test flags["max"] == one
    flags["max2", LLVM.ModuleFlagBehavior.Max] = one
    flags["min2", LLVM.ModuleFlagBehavior.Min] = two
    @test occursin("!{i32 7, !\"max2\", i32 1}", string(mod))
    @test occursin("!{i32 8, !\"min2\", i32 2}", string(mod))
    @test length(flags) == 4
    @test verification_error(mod) === nothing
    @test flag_behavior(flags, "max") === LLVM.ModuleFlagBehavior.Max
    @test flag_behavior(flags, "min2") === LLVM.ModuleFlagBehavior.Min
    @test flag_behavior(flags, "none") === nothing
    @test get(flags, "max", nothing) == one
    @test get(flags, "none", nothing) === nothing
    dispose(mod)
end

# the behavior of a flag is that of the first one with its name, which can be repeated for
# `Require` flags, and the behavior can be encoded using any integer type
@dispose ctx=Context() begin
    mod = parse(LLVM.Module, """
        !llvm.module.flags = !{!0, !1, !2}
        !0 = !{i32 3, !"flag", !{!"other", i1 true}}
        !1 = !{i32 1, !"flag", i32 2}
        !2 = !{i1 true, !"other", i1 true}
        """)
    @test verification_error(mod) === nothing
    @test flag_behavior(mod.flags, "flag") === LLVM.ModuleFlagBehavior.Require
    @test mod.flags["flag"] isa MDTuple
    @test flag_behavior(mod.flags, "other") === LLVM.ModuleFlagBehavior.Error
    dispose(mod)
end

# instruction metadata and module flags can be iterated
@dispose ctx=Context() builder=IRBuilder() mod=LLVM.Module("SomeModule") begin
    ft = LLVM.FunctionType(LLVM.VoidType())
    fn = LLVM.Function(mod, "SomeFunction", ft)
    position!(builder, LLVM.at_end(BasicBlock(fn, "entry")))
    inst = ret!(builder)

    md = inst.metadata
    @test isempty(md)
    @test length(md) == 0
    node = MDNode([MDString("foo")])
    md["foo"] = node
    @test collect(md) == [MDKind("foo") => node]
    @test length(md) == 1

    flags = mod.flags
    @test isempty(flags)
    val = Metadata(ConstantInt(Int32(42)))
    flags["foo", LLVM.API.LLVMModuleFlagBehaviorError] = val
    @test collect(flags) == ["foo" => val]
    @test length(flags) == 1
end

end

@testset "collection inputs" begin

# functions that take collections of IR objects accept any vector, like the views of the IR
@dispose ctx=Context() mod=LLVM.Module("SomeModule") builder=IRBuilder() begin
    i32 = LLVM.Int32Type()
    st = LLVM.StructType([i32, i32])
    ft = LLVM.FunctionType(st, [i32, i32, LLVM.PointerType(i32)])
    f = LLVM.Function(mod, "f", ft)
    x, y, ptr = f.parameters
    entry = BasicBlock(f, "entry")
    position!(builder, LLVM.at_end(entry))

    idxs = @view LLVM.Value[x, y][1:1]
    gep = gep!(builder, i32, ptr, idxs)
    @test gep.operands[2] == x
    gep = inbounds_gep!(builder, i32, ptr, idxs)
    @test gep.operands[2] == x

    c = ConstantStruct(@view LLVM.Constant[ConstantInt(Int32(1)), ConstantInt(Int32(2))][1:2])
    @test ConstantStruct(c.elements) == c
    @test ConstantStruct(st, c.elements).value_type == st
    @test const_gep(i32, null(LLVM.PointerType(i32)), @view(LLVM.Constant[ConstantInt(1)][:])) isa Constant

    callee = LLVM.Function(mod, "g", LLVM.FunctionType(LLVM.VoidType()))
    bundles = [OperandBundle("deopt", LLVM.Value[x])]
    call = call!(builder, callee.function_type, callee, LLVM.Value[], @view(bundles[1:1]))
    @test length(call.operand_bundles) == 1

    ret!(builder, @view LLVM.Value[x, y][1:2])
    @test verify(mod) === nothing

    # dictionaries of values
    g = clone(f; value_map=IdDict{LLVM.Value,LLVM.Value}(y => ConstantInt(Int32(0))))
    @test length(g.parameters) == 2
    @test verify(mod) === nothing

    md = MDNode(@view LLVM.Metadata[MDString("a"), MDString("b")][1:2])
    @test length(md.operands) == 2
end

# including empty vectors without an element type, as returned by `collect(())`
@dispose ctx=Context() mod=LLVM.Module("SomeModule") builder=IRBuilder() begin
    none = collect(())
    @test none isa Vector{Union{}}

    ft = LLVM.FunctionType(LLVM.VoidType(), none)
    @test isempty(ft.parameters)
    @test isempty(LLVM.StructType(none).elements)
    @test isempty(ConstantStruct(none).elements)
    @test isempty(MDNode(none).operands)
    @test isempty(OperandBundle("deopt", none).inputs)

    f = LLVM.Function(mod, "f", ft)
    position!(builder, LLVM.at_end(BasicBlock(f, "entry")))
    @test isempty(call!(builder, ft, f, none).arguments)
    @test isempty(call!(builder, ft, f, none, OperandBundle[]).arguments)
    ret!(builder)
    @test verify(mod) === nothing
end

end

end

@testset "renamed functions" begin
    for name in (:is_opaque, :is_atomic, :available,
                 :set_transform!, :linkinglayercreator!, :targetmachinebuilder!,
                 :debuglocation, :debuglocation!, :threadlocalmode, :threadlocalmode!)
        @test !isdefined(LLVM, name)
    end
end
