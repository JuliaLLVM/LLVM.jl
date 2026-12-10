@testset "atomics" begin

O = LLVM.API
NA, UN, MO = O.LLVMAtomicOrderingNotAtomic, O.LLVMAtomicOrderingUnordered,
             O.LLVMAtomicOrderingMonotonic
AC, RE, AR = O.LLVMAtomicOrderingAcquire, O.LLVMAtomicOrderingRelease,
             O.LLVMAtomicOrderingAcquireRelease
SC = O.LLVMAtomicOrderingSequentiallyConsistent

@testset "orderings" begin
    @test is_stronger(SC, AR) && is_stronger(AR, AC) && is_stronger(AR, RE)
    @test !is_stronger(AC, RE) && !is_stronger(RE, AC) && !is_stronger(MO, MO)
    @test is_stronger(MO, UN) && is_stronger(UN, NA)
    @test is_acquire_or_stronger(AC) && is_acquire_or_stronger(SC) && !is_acquire_or_stronger(RE)
    @test is_release_or_stronger(RE) && is_release_or_stronger(AR) && !is_release_or_stronger(AC)
    @test merged_ordering(AC, RE) == AR
    @test merged_ordering(RE, AC) == AR
    @test merged_ordering(MO, AC) == AC
    @test merged_ordering(SC, RE) == SC
    @test strongest_failure_ordering(RE) == MO
    @test strongest_failure_ordering(AR) == AC
    @test strongest_failure_ordering(SC) == SC
    @test_throws ArgumentError strongest_failure_ordering(UN)

    @test parse(O.LLVMAtomicOrdering, "acq_rel") == AR
    @test parse(O.LLVMAtomicOrdering, "acquire_release") == AR
    @test parse(O.LLVMAtomicOrdering, "seq_cst") == SC
    @test parse(O.LLVMAtomicOrdering, "sequentially_consistent") == SC
    @test_throws ArgumentError parse(O.LLVMAtomicOrdering, "consume")
    @test parse(O.LLVMAtomicRMWBinOp, "add") == O.LLVMAtomicRMWBinOpAdd
    @test parse(O.LLVMAtomicRMWBinOp, "fminimum") == O.LLVMAtomicRMWBinOpFMinimum
    @test_throws ArgumentError parse(O.LLVMAtomicRMWBinOp, "mul")
end

@testset "builders" begin
@dispose ctx=Context() builder=IRBuilder() mod=LLVM.Module("atomics") begin
    T_int = LLVM.Int32Type()
    T_float = LLVM.FloatType()
    T_ptr = LLVM.PointerType(T_int)
    ptr_str = supports_typed_pointers(ctx) ? "i32\\* %0" : "ptr %0"
    f = LLVM.Function(mod, "f", LLVM.FunctionType(LLVM.VoidType(), [T_ptr, T_int, T_float]))
    ptr, int, float = f.parameters
    position!(builder, LLVM.at_end(BasicBlock(f, "entry")))

    ld = load!(builder, T_int, ptr; ordering=AC, scope="agent", align=8, volatile=true)
    @test occursin(Regex("load atomic volatile i32, $ptr_str syncscope\\(\"agent\"\\) acquire, align 8"),
                   string(ld))
    @test ld.ordering == AC && ld.syncscope.name == "agent" && ld.volatile
    @test !isatomic(load!(builder, T_int, ptr))

    st = store!(builder, int, ptr; ordering=RE, align=4)
    @test occursin(Regex("store atomic i32 %1, $ptr_str release, align 4"), string(st))

    fn = fence!(builder, AR; scope="workgroup")
    @test occursin("fence syncscope(\"workgroup\") acq_rel", string(fn))
    @test fn.ordering == AR
    fn.ordering = SC
    @test fn.ordering == SC

    rmw = atomic_rmw!(builder, O.LLVMAtomicRMWBinOpAdd, ptr, int, MO; align=16, volatile=true)
    @test occursin(Regex("atomicrmw volatile add $ptr_str, i32 %1 monotonic, align 16"), string(rmw))
    rmw.ordering = AC
    @test rmw.ordering == AC
    @test_throws "at least monotonic" rmw.ordering = UN
    @test_throws "Fences must have" fn.ordering = MO

    cx = atomic_cmpxchg!(builder, ptr, int, int, AR; scope="agent", weak=true)
    @test occursin(Regex("cmpxchg weak $ptr_str, i32 %1, i32 %1 syncscope\\(\"agent\"\\) acq_rel acquire"),
                   string(cx))
    @test merged_ordering(cx) == AR
    @test_throws "no property `ordering`" cx.ordering
    @test_throws "no property `ordering`" cx.ordering = SC
    cx2 = atomic_cmpxchg!(builder, ptr, int, int, RE, AC)
    @test cx2.success_ordering == RE && cx2.failure_ordering == AC
    @test atomic_cmpxchg!(builder, ptr, int, int, SC).failure_ordering == SC

    ret!(builder)
    @test verify(mod) === nothing

    # invalid IR is rejected before building it
    position!(builder, LLVM.at_end(BasicBlock(f, "invalid")))
    @test_throws "release semantics, got release" load!(builder, T_int, ptr; ordering=RE)
    @test_throws "synchronization scope" load!(builder, T_int, ptr; scope="agent")
    @test_throws "acquire semantics, got acquire" store!(builder, int, ptr; ordering=AC)
    @test_throws "power-of-two number of bytes" load!(builder, LLVM.IntType(7), ptr; ordering=MO)
    @test_throws "power of 2" load!(builder, T_int, ptr; align=3)
    @test_throws "ordering, got monotonic" fence!(builder, MO)
    @test_throws "Fences must have" fence!(builder, MO, SyncScope("agent"))
    @test_throws "at least monotonic, got unordered" atomic_rmw!(builder, O.LLVMAtomicRMWBinOpAdd, ptr, int, UN)
    @test_throws "atomicrmw fadd requires a floating-point value" atomic_rmw!(builder, O.LLVMAtomicRMWBinOpFAdd, ptr, int, MO)
    @test_throws "atomicrmw add requires an integer value" atomic_rmw!(builder, O.LLVMAtomicRMWBinOpAdd, ptr, float, MO)
    @test_throws "integer or pointer values" atomic_cmpxchg!(builder, ptr, float, float, SC)
    @test_throws "same type" atomic_cmpxchg!(builder, ptr, int, float, SC)
    @test_throws "release or acq_rel, got release" atomic_cmpxchg!(builder, ptr, int, int, SC, RE)
    @test_throws "got success=unordered and failure=unordered" atomic_cmpxchg!(builder, ptr, int, int, UN, UN)
    LLVM.isavailable(O.LLVMAtomicRMWBinOpFMaximumNum) ||
        @test_throws "atomicrmw operation fmaximumnum is not supported" atomic_rmw!(builder, O.LLVMAtomicRMWBinOpFMaximumNum, ptr, float, MO)
    @test_throws "at least monotonic, got 3" strongest_failure_ordering(O.LLVMAtomicOrdering(3))
    @test_throws "atomicrmw operation 1000 is not supported" atomic_rmw!(builder, O.LLVMAtomicRMWBinOp(1000), ptr, int, MO)
    @test isempty(builder.insert_block.instructions)
end
end

@testset "metadata" begin
@dispose ctx=Context() builder=IRBuilder() mod=LLVM.Module("atomics") begin
    T_int = LLVM.Int32Type()
    f = LLVM.Function(mod, "f", LLVM.FunctionType(T_int, [LLVM.PointerType(T_int), T_int]))
    ptr, int = f.parameters
    position!(builder, LLVM.at_end(BasicBlock(f, "entry")))

    rmw = atomic_rmw!(builder, O.LLVMAtomicRMWBinOpAdd, ptr, int, MO)
    mmra!(rmw, "amdgpu-as" => "local")
    tag = rmw.metadata["mmra"]
    @test length(tag.operands) == 2
    mmra!(rmw, "amdgpu-as" => "local", "amdgpu-as" => "global")
    @test length(rmw.metadata["mmra"].operands) == 2
    @test all(op -> op isa MDNode, rmw.metadata["mmra"].operands)
    mmra!(rmw)
    @test !haskey(rmw.metadata, "mmra")
    if LLVM.version() >= v"19"
        @test supports_mmra(rmw)
        @test supports_mmra(load!(builder, T_int, ptr))
        @test supports_mmra(fence!(builder, AC))
        @test !supports_mmra(add!(builder, int, int))
    else
        @test_throws ErrorException supports_mmra(rmw)
    end

    mmra!(rmw, "amdgpu-as" => "local")
    rmw.metadata["amdgpu.no.fine.grained.memory"] = MDNode(Metadata[])
    rmw.metadata[LLVM.MD_range] = MDNode([ConstantInt(Int32(0)), ConstantInt(Int32(10))])
    cx = atomic_cmpxchg!(builder, ptr, int, int, MO)
    copy_atomic_metadata!(cx, rmw)
    @test haskey(cx.metadata, "mmra")
    @test haskey(cx.metadata, "amdgpu.no.fine.grained.memory")
    @test !haskey(cx.metadata, LLVM.MD_range)

    ret!(builder, rmw)
end
end

@testset "expansion" begin
@dispose ctx=Context() builder=IRBuilder() mod=LLVM.Module("expansion") begin
    T_i8, T_i32, T_float = LLVM.Int8Type(), LLVM.Int32Type(), LLVM.FloatType()
    function newfun(name, T)
        f = LLVM.Function(mod, name, LLVM.FunctionType(T, [LLVM.PointerType(T), T]))
        position!(builder, LLVM.at_end(BasicBlock(f, "entry")))
        return f, f.parameters...
    end

    # computing the values of atomic operations
    f, ptr, val = newfun("value", T_i32)
    ret!(builder, atomic_rmw_value!(builder, O.LLVMAtomicRMWBinOpSub, val, val))
    @test occursin("sub i32", string(f))
    for (op, intr) in (O.LLVMAtomicRMWBinOpFMax => "llvm.maxnum",
                       O.LLVMAtomicRMWBinOpFMin => "llvm.minnum",
                       O.LLVMAtomicRMWBinOpFMaximum => "llvm.maximum",
                       O.LLVMAtomicRMWBinOpFMinimum => "llvm.minimum",
                       O.LLVMAtomicRMWBinOpFMaximumNum => "llvm.maximumnum",
                       O.LLVMAtomicRMWBinOpFMinimumNum => "llvm.minimumnum")
        LLVM.isavailable(op) || continue
        f, ptr, val = newfun("value_" * last(split(intr, '.')), T_float)
        ret!(builder, atomic_rmw_value!(builder, op, val, val))
        @test occursin("call float @$intr.f32(", string(f))
    end
    if LLVM.isavailable(O.LLVMAtomicRMWBinOpUIncWrap)
        f, ptr, val = newfun("uinc", T_i32)
        ret!(builder, atomic_rmw_value!(builder, O.LLVMAtomicRMWBinOpUIncWrap, val, val))
    end
    f, ptr, val = newfun("cas", T_i32)
    loaded, success = atomic_cmpxchg_value!(builder, ptr, val, val; align=4)
    @test success.value_type == LLVM.Int1Type()
    ret!(builder, loaded)
    @test occursin("select", string(f))

    # lowering to non-atomic code
    f, ptr, val = newfun("lower_rmw", T_i32)
    rmw = atomic_rmw!(builder, O.LLVMAtomicRMWBinOpAdd, ptr, val, SC)
    ret!(builder, rmw)
    @test lower_atomic!(rmw)
    @test !occursin("= atomicrmw", string(f))
    f, ptr, val = newfun("lower_aligned", T_i32)
    rmw = atomic_rmw!(builder, O.LLVMAtomicRMWBinOpAdd, ptr, val, SC; align=2, volatile=true)
    ret!(builder, rmw)
    @test lower_atomic!(rmw)
    @test occursin(r"load volatile i32, .*, align 2", string(f))
    @test occursin(r"store volatile i32 .*, align 2", string(f))
    f, ptr, val = newfun("lower_cmpxchg", T_i32)
    cx = atomic_cmpxchg!(builder, ptr, val, val, SC)
    ret!(builder, extract_value!(builder, cx, 0))
    @test lower_atomic!(cx)
    @test !occursin("= cmpxchg", string(f))
    f, ptr, val = newfun("lower_volatile_cmpxchg", T_i32)
    cx = atomic_cmpxchg!(builder, ptr, val, val, SC; volatile=true)
    ret!(builder, extract_value!(builder, cx, 0))
    @test lower_atomic!(cx)
    @test occursin(r"br i1 .*, label %cmpxchg.store, label %cmpxchg.end", string(f))
    @test !occursin("select", string(f))

    # lowering like LLVM, which drops the volatility and the alignment
    f, ptr, val = newfun("lower_llvm", T_i32)
    rmw = atomic_rmw!(builder, O.LLVMAtomicRMWBinOpAdd, ptr, val, SC; align=2, volatile=true)
    ret!(builder, rmw)
    @test lower_atomic!(rmw; use_llvm=true)
    @test occursin(r"load i32, .*, align 4", string(f))
    @test occursin(r"store i32 .*, align 4", string(f))
    f, ptr, val = newfun("lower_llvm_cmpxchg", T_i32)
    cx = atomic_cmpxchg!(builder, ptr, val, val, SC; align=2, volatile=true)
    ret!(builder, extract_value!(builder, cx, 0))
    @test lower_atomic!(cx; use_llvm=true)
    ir = string(f)
    @test occursin("select", ir) && !occursin("volatile", ir)
    # (from LLVM 20 on, a cmpxchg keeps its alignment)
    align = LLVM.version() >= v"20" ? 2 : 4
    @test occursin(Regex("load i32, .*, align $align"), ir)
    @test occursin(Regex("store i32 .*, align $align"), ir)
    # (from LLVM 17 on, using constrained intrinsics in strictfp functions)
    f, ptr, val = newfun("lower_llvm_strictfp", T_float)
    push!(f.function_attributes, EnumAttribute("strictfp"))
    rmw = atomic_rmw!(builder, O.LLVMAtomicRMWBinOpFAdd, ptr, val, MO)
    ret!(builder, rmw)
    @test lower_atomic!(rmw; use_llvm=true)
    @test occursin("llvm.experimental.constrained.fadd", string(f)) == (LLVM.version() >= v"17")

    # expanding to a cmpxchg loop
    f, ptr, val = newfun("expand", T_float)
    rmw = atomic_rmw!(builder, O.LLVMAtomicRMWBinOpFAdd, ptr, val, AR; scope="agent")
    mmra!(rmw, "amdgpu-as" => "global")
    ret!(builder, rmw)
    @test expand_to_cmpxchg!(rmw)
    ir = string(f)
    @test occursin(r"load atomic i32, .* syncscope\(\"agent\"\) monotonic", ir)
    @test !occursin("load atomic float", ir)
    @test occursin(r"cmpxchg .* i32 .* syncscope\(\"agent\"\) acq_rel acquire", ir)
    @test !occursin("= atomicrmw", ir)
    LLVM.version() >= v"19" && @test occursin(r"cmpxchg .*!mmra", ir)
    if LLVM.version() >= v"20"   # vector fadd
        T_vec = LLVM.VectorType(T_float, 2)
        f, ptr, val = newfun("expand_vector", T_vec)
        rmw = atomic_rmw!(builder, O.LLVMAtomicRMWBinOpFAdd, ptr, val, MO)
        ret!(builder, rmw)
        @test expand_to_cmpxchg!(rmw)
        @test occursin(r"load atomic i64", string(f))
    end

    # expanding partword atomics
    f, ptr, val = newfun("partword_add", T_i8)
    rmw = atomic_rmw!(builder, O.LLVMAtomicRMWBinOpAdd, ptr, val, MO; align=1)
    ret!(builder, rmw)
    @test expand_partword!(rmw, 4)
    @test occursin(r"cmpxchg .* i32 .* monotonic monotonic", string(f))
    @test occursin(r"%AlignedAddr = getelementptr i8, ", string(f))
    @test !occursin(r"ptrmask|inttoptr", string(f))
    f, ptr, val = newfun("partword_volatile", T_i8)
    rmw = atomic_rmw!(builder, O.LLVMAtomicRMWBinOpMax, ptr, val, MO; align=1, volatile=true)
    ret!(builder, rmw)
    @test expand_partword!(rmw, 4)
    @test occursin(r"load atomic volatile i32", string(f))
    @test occursin(r"cmpxchg volatile .* i32", string(f))
    f, ptr, val = newfun("partword_or", T_i8)
    rmw = atomic_rmw!(builder, O.LLVMAtomicRMWBinOpOr, ptr, val, MO; align=1)
    ret!(builder, rmw)
    @test expand_partword!(rmw, 4)
    @test occursin(r"atomicrmw or .* i32 .* monotonic, align 4", string(f))
    f, ptr, val = newfun("partword_cmpxchg", T_i8)
    cx = atomic_cmpxchg!(builder, ptr, val, val, AR; align=1)
    ret!(builder, extract_value!(builder, cx, 0))
    @test expand_partword!(cx, 4)
    @test occursin("partword.cmpxchg.loop", string(f))
    f, ptr, val = newfun("partword_bad_alignment", LLVM.Int16Type())
    rmw = atomic_rmw!(builder, O.LLVMAtomicRMWBinOpAdd, ptr, val, MO; align=1)
    ret!(builder, rmw)
    before = string(f)
    @test_throws ArgumentError expand_partword!(rmw, 4)
    @test string(f) == before
    @test_throws ArgumentError partword_mask!(builder, LLVM.Int16Type(), ptr;
                                               align=1, word_size=4)
    @test string(f) == before
    @test_throws ArgumentError partword_mask!(builder, LLVM.StructType([T_i32]), ptr;
                                               align=4, word_size=4)
    @test string(f) == before
    f, ptr, val = newfun("partword_pointer", LLVM.PointerType(T_i8))
    cx = atomic_cmpxchg!(builder, ptr, val, val, MO)
    ret!(builder, extract_value!(builder, cx, 0))
    before = string(f)
    @test_throws ArgumentError expand_partword!(cx, 16)
    @test string(f) == before
    f, ptr, val = newfun("wordsized", T_i32)
    rmw = atomic_rmw!(builder, O.LLVMAtomicRMWBinOpAdd, ptr, val, MO)
    ret!(builder, rmw)
    @test !expand_partword!(rmw, 4)
    @test occursin("= atomicrmw add", string(f))

    # in strictfp functions, the value is computed with constrained floating-point operations
    # on the versions of LLVM where LLVM's own lowering and expansions do so, and the
    # volatility and alignment are preserved as usual
    for strictfp in (false, true),
        (name, T, expand!, since, preserved) in
            (("lower", T_float, lower_atomic!, v"17", r"store volatile float .*, align 2"),
             ("expand", T_float, expand_to_cmpxchg!, v"17", r"cmpxchg volatile .*, align 2"),
             ("partword", LLVM.HalfType(), rmw->expand_partword!(rmw, 4), v"19",
              r"cmpxchg volatile .*, align 4"))
        f, ptr, val = newfun("$(name)_strictfp_$(strictfp)", T)
        strictfp && push!(f.function_attributes, EnumAttribute("strictfp"))
        rmw = atomic_rmw!(builder, O.LLVMAtomicRMWBinOpFAdd, ptr, val, MO; align=2,
                          volatile=true)
        ret!(builder, rmw)
        @test expand!(rmw)
        ir = string(f)
        constrained = strictfp && LLVM.version() >= since
        @test occursin("llvm.experimental.constrained.fadd", ir) == constrained
        @test occursin(r"= fadd (float|half)", ir) == !constrained
        @test occursin(preserved, ir)
    end

    # accessing a value in the word that contains it
    f, ptr, val = newfun("mask", T_i8)
    before = string(f)
    @test_throws "partword address must be a pointer" partword_mask!(
        builder, T_i8, ConstantInt(Int32(0)); align=1, word_size=4)
    @test string(f) == before
    pm = partword_mask!(builder, T_i8, ptr; align=1, word_size=4)
    @test pm.word_type == T_i32 && pm.value_type == T_i8 && pm.aligned_addr_alignment == 4
    @test pm.inv_mask !== nothing
    word = load!(builder, pm.word_type, pm.aligned_addr; align=pm.aligned_addr_alignment)
    new_word = insert_masked_value!(builder, word, val, pm)
    store!(builder, new_word, pm.aligned_addr; align=pm.aligned_addr_alignment)
    ret!(builder, extract_masked_value!(builder, word, pm))
    # (the address of the word is computed with pointer arithmetic, keeping provenance)
    ir = string(f)
    @test occursin(r"%PtrLSB = and i64 %.*, 3", ir)
    @test occursin(r"%AlignedAddr = getelementptr i8, .* %[^,]*, i64 %", ir)
    @test !occursin(r"ptrmask|inttoptr", ir)
    f, ptr, val = newfun("mask_aligned", T_i8)
    pm = partword_mask!(builder, T_i8, ptr; align=4, word_size=4)
    @test pm.word_type == T_i32 && pm.aligned_addr_alignment == 4
    word = load!(builder, pm.word_type, pm.aligned_addr; align=pm.aligned_addr_alignment)
    ret!(builder, extract_masked_value!(builder, word, pm))
    @test !occursin(r"PtrLSB|getelementptr|ptrtoint", string(f))
    f, ptr, val = newfun("mask_sizes", T_i32)
    pm = partword_mask!(builder, T_i32, ptr; align=4, word_size=4)
    @test pm.inv_mask === nothing
    before = string(f)
    pm = partword_mask!(builder, T_i32, ptr; align=1, word_size=4)
    @test pm.inv_mask === nothing && pm.aligned_addr_alignment == 1
    @test string(f) == before
    @test_throws "partword address must be a pointer" partword_mask!(
        builder, T_i32, ConstantInt(Int32(0)); align=1, word_size=4)
    @test string(f) == before
    pm = partword_mask!(builder, T_i32, ptr; align=4, word_size=8)
    @test pm.word_type == LLVM.Int64Type()
    @test occursin("i64 4294967295", string(f))
    ret!(builder, val)
    @dispose mod_as=LLVM.Module("expansion_as") begin
        # addresses whose index type is narrower than the pointer, on a big-endian target
        mod_as.datalayout = "E-p1:64:64:64:32"
        f = LLVM.Function(mod_as, "mask_as",
                          LLVM.FunctionType(T_i8, [LLVM.PointerType(T_i8, 1), T_i8]))
        ptr, val = f.parameters
        position!(builder, LLVM.at_end(BasicBlock(f, "entry")))
        pm = partword_mask!(builder, T_i8, ptr; align=1, word_size=4)
        @test pm.aligned_addr.value_type.addrspace == 1
        word = load!(builder, pm.word_type, pm.aligned_addr; align=pm.aligned_addr_alignment)
        ret!(builder, extract_masked_value!(builder, word, pm))
        ir = string(f)
        @test occursin(r"%PtrLSB = and i32 %.*, 3", ir)
        @test occursin(r"%AlignedAddr = getelementptr i8, .* %[^,]*, i32 %", ir)
        @test occursin(r"xor i32 %PtrLSB, 3", ir)
        @test verify(mod_as) === nothing
    end
    @dispose mod_ni=LLVM.Module("expansion_ni") begin
        mod_ni.datalayout = "e-p1:64:64-ni:1"
        f = LLVM.Function(mod_ni, "mask_ni",
                          LLVM.FunctionType(T_i8, [LLVM.PointerType(T_i8, 1), T_i8]))
        ptr, val = f.parameters
        position!(builder, LLVM.at_end(BasicBlock(f, "entry")))
        @test_throws "non-integral pointer representation" partword_mask!(
            builder, T_i8, ptr; align=1, word_size=4)
        ret!(builder, val)
        @test verify(mod_ni) === nothing
    end
    @dispose mod32=LLVM.Module("expansion32") begin
        # words that are wider than the index type
        mod32.datalayout = "e-p:32:32"
        f = LLVM.Function(mod32, "mask_index32",
                          LLVM.FunctionType(T_i8, [LLVM.PointerType(T_i8), T_i8]))
        ptr, val = f.parameters
        position!(builder, LLVM.at_end(BasicBlock(f, "entry")))
        pm = partword_mask!(builder, T_i8, ptr; align=1, word_size=8)
        @test pm.word_type == LLVM.Int64Type() && pm.shift.value_type == LLVM.Int64Type()
        word = load!(builder, pm.word_type, pm.aligned_addr; align=pm.aligned_addr_alignment)
        ret!(builder, extract_masked_value!(builder, word, pm))
        @test occursin(r"%PtrLSB = and i32 %.*, 7", string(f))
        @test verify(mod32) === nothing
    end

    # casting atomics to integers
    f, ptr, val = newfun("cast", T_float)
    ld = load!(builder, T_float, ptr; ordering=AC, align=4)
    st = store!(builder, val, ptr; ordering=RE, align=4, volatile=true)
    xchg = atomic_rmw!(builder, O.LLVMAtomicRMWBinOpXchg, ptr, val, MO)
    ret!(builder, fadd!(builder, ld, xchg))
    new_ld = cast_atomic_to_integer!(ld)
    @test new_ld.value_type == T_i32 && new_ld.ordering == AC
    new_st = cast_atomic_to_integer!(st)
    @test new_st.volatile && new_st.ordering == RE
    new_xchg = cast_atomic_to_integer!(xchg)
    @test new_xchg.value_type == T_i32
    @test cast_atomic_to_integer!(new_ld) == new_ld

    @test verify(mod) === nothing
end
end

end
