@testset "interop" begin

using LLVM.Interop
using InteractiveUtils

# the tests below use Julia's JIT, so check whether it uses opaque pointers or not.
# note that the default context used in generated functions may behave differently,
# but that does not matter (as typed IR can be linked with opaque IR).
supports_typed_ptrs = let
    ir = sprint(io->code_llvm(io, unsafe_load, Tuple{Ptr{Int}}))
    if occursin(r"load i64, i64\* .+, align 1", ir)
        true
    elseif occursin(r"load i64, ptr .+, align 1", ir)
        false
    else
        error("could not determine whether Julia uses typed pointers")
    end
end

# how long it takes to compile code when expanding a generator
function compile_time(@nospecialize(f), @nospecialize(tt))
    Base.cumulative_compile_timing(true)
    try
        t0 = Base.cumulative_compile_time_ns()[1]
        code_lowered(f, tt; generated=true)
        return Base.cumulative_compile_time_ns()[1] - t0
    finally
        Base.cumulative_compile_timing(false)
    end
end

@testset "base" begin

# hand-written generators, using `generate_llvmcall`
@generated function foo()
    generate_llvmcall(Nothing, Tuple{}) do builder
        nothing
    end
end
@test foo() === nothing

@generated function bar()
    generate_llvmcall(Int, Tuple{}) do builder
        ConstantInt(convert(LLVMType, Int), 42)
    end
end
@test bar() == 42

@generated function baz(i)
    generate_llvmcall(Int, Tuple{i}, :i) do builder, i
        add!(builder, i, ConstantInt(i.value_type, 42))
    end
end
@test baz(1) == 43

# expanding a generator for new argument types shouldn't compile code, unless the callback
# itself specializes on them
gen_identity(builder, x, n) = (@nospecialize; x)
@generated nocompile(x, ::Val{N}) where {N} =
    generate_llvmcall(gen_identity, x, Tuple{x, Val{N}}, :x, :nothing)
compile_time(nocompile, Tuple{Int, Val{1}})
@test compile_time(nocompile, Tuple{Int32, Val{2}}) == 0
@test compile_time(nocompile, Tuple{UInt8, Val{:x}}) == 0
@test nocompile(UInt8(42), Val(:x)) === UInt8(42)

# the pattern recommended by the docstring of `generate_llvmcall`
function emit_scale(builder, T, x)
    @nospecialize
    mul!(builder, x, ConstantInt(convert(LLVMType, T), sizeof(T)))
end
@generated scale(x::T) where {T<:Integer} =
    generate_llvmcall(emit_scale, T, Tuple{Type{T}, T}, T, :x)
@test scale(Int64(3)) === Int64(24)
@test compile_time(scale, Tuple{Int32}) == 0
@test scale(Int16(3)) === Int16(6)

@eval struct GhostType end
@eval struct NonGhostType1
    x::Int
end
@eval mutable struct NonGhostType2 end

@test isboxed(NonGhostType2)
@test isghosttype(GhostType)
@test !isghosttype(NonGhostType1)
@test !isghosttype(NonGhostType2)

@dispose ctx=Context() begin
    @test isboxed(NonGhostType2)
    @test isghosttype(GhostType)
    @test !isghosttype(NonGhostType1)
    @test !isghosttype(NonGhostType2)
end

# isghosttype(::Type) implements the rule of Julia's code generator, so compare it to the
# type that the code generator produces
@eval struct GhostWrapper
    x::Nothing
    y::GhostType
end
@eval struct GhostParametric{T}
    x::T
end
let captured = 1
    global ghost_types = [
        Nothing, Missing, Tuple{}, NamedTuple{()}, GhostType, GhostWrapper,
        NTuple{3,Nothing}, Tuple{Nothing,GhostType}, Some{Nothing}, GhostParametric{Nothing},
        Val{1}, Val{:x}, typeof(sin), typeof(() -> 1), Base.Fix1{typeof(+),Nothing},
        Union{}, Core.TypeofBottom, Type{Union{}},
        Int, Bool, Float32, Ptr{Int}, Ptr{Nothing}, Complex{Int}, Tuple{Int,Nothing},
        GhostParametric{Int}, Some{Int}, typeof(() -> captured), NonGhostType1,
        NonGhostType2, Base.RefValue{Nothing}, Symbol, String, Vector{Int}, Vector,
        Any, Type, Type{Int}, Type{Nothing}, DataType, UnionAll, Union{Int,Nothing},
        Union{Nothing,Missing}, Union{Val{1},Val{2}}, Integer, Tuple, Tuple{Vararg{Int}},
    ]
end
for T in ghost_types
    codegen = @dispose ctx=Context() begin
        isghosttype(convert(LLVMType, T; allow_boxed=true))
    end
    @test (T, isghosttype(T)) == (T, codegen)
end

# the check can be constant-folded
@test only(Base.return_types(() -> Val(isghosttype(Nothing)))) === Val{true}
@test only(Base.return_types(() -> Val(isghosttype(Int)))) === Val{false}

end

@testset "llvmgenerated" begin

@llvmgenerated builder function lg_add(x::T, y::T)::T where {T<:Integer}
    add!(builder, x, y)
end
@test lg_add(1, 2) === 3
@test lg_add(Int32(1), Int32(2)) === Int32(3)
ir = sprint(io->code_llvm(io, lg_add, Tuple{Int, Int}; debuginfo=:none))
@test occursin(r"add i64", ir)
@test !occursin(r"call", ir)

# statically-known arguments are not passed, but bound to their value
@llvmgenerated builder function lg_static(::Val{N}, ::Type{T}, x::T)::T where {N, T}
    add!(builder, x, ConstantInt(convert(LLVMType, T), N))
end
@test lg_static(Val(3), Int, 4) === 7
@test lg_static(Val(3), Int32, Int32(4)) === Int32(7)

# varargs are bound to a tuple, preserving the position of static arguments
@llvmgenerated builder function lg_vararg(x::Int, rest...)::Int
    @test rest[2] === Val(100)
    @test rest[4] === nothing
    acc = x
    for val in rest
        val isa LLVM.Value && (acc = add!(builder, acc, val))
    end
    acc
end
@test lg_vararg(1, 2, Val(100), 3, nothing, 4) === 10

@llvmgenerated builder function lg_explicit_vararg(x::Int, rest::Vararg{Int,N})::Int where N
    acc = x
    for val in rest
        acc = add!(builder, acc, val)
    end
    acc
end
@test lg_explicit_vararg(1) === 1
@test lg_explicit_vararg(1, 2, 3) === 6

@llvmgenerated builder function lg_bare_vararg(x::Int, rest::Vararg)::Int
    acc = x
    for val in rest
        val isa LLVM.Value && (acc = add!(builder, acc, val))
    end
    acc
end
@test lg_bare_vararg(1) === 1
@test lg_bare_vararg(1, 2, Val(3), 4) === 7

@llvmgenerated builder function lg_core_vararg(x::Int, rest::Core.Vararg{Int,N})::Int where N
    acc = x
    for val in rest
        acc = add!(builder, acc, val)
    end
    acc
end
@test lg_core_vararg(1) === 1
@test lg_core_vararg(1, 2, 3) === 6

# Bool arguments and return values lower to i8
@llvmgenerated builder function lg_iszero(x::Int)::Bool
    cmp = icmp!(builder, LLVM.API.LLVMIntEQ, x, ConstantInt(0))
    zext!(builder, cmp, ConstantInt(Int8(0)).value_type)
end
@test lg_iszero(0) === true
@test lg_iszero(1) === false

# returning nothing
@llvmgenerated builder function lg_store(ptr::Ptr{Int}, val::Int)::Nothing
    T_ptr = LLVM.PointerType(convert(LLVMType, Int))
    if !(ptr.value_type isa LLVM.PointerType)
        ptr = inttoptr!(builder, ptr, T_ptr)
    elseif supports_typed_pointers(context())
        ptr = bitcast!(builder, ptr, T_ptr)
    end
    store!(builder, val, ptr)
    nothing
end
let r = Ref(0)
    GC.@preserve r lg_store(Base.unsafe_convert(Ptr{Int}, r), 42)
    @test r[] == 42
end

# control flow, emitting returns explicitly
@llvmgenerated builder function lg_select(c::Bool, x::Int, y::Int)::Int
    f = current_function(builder)
    then_bb = BasicBlock(f, "then")
    else_bb = BasicBlock(f, "else")
    br!(builder, trunc!(builder, c, LLVM.Int1Type()), then_bb, else_bb)
    position!(builder, LLVM.at_end(then_bb))
    ret!(builder, x)
    position!(builder, LLVM.at_end(else_bb))
    ret!(builder, y)
end
@test lg_select(true, 1, 2) === 1
@test lg_select(false, 1, 2) === 2

# non-returning functions
@llvmgenerated builder function lg_trap()::Union{}
    ft = LLVM.FunctionType(LLVM.VoidType())
    call!(builder, ft, LLVM.Function(current_module(builder), "llvm.trap", ft))
    nothing
end
@test only(Base.return_types(lg_trap, Tuple{})) === Union{}
ir = sprint(io->code_llvm(io, lg_trap, Tuple{}; debuginfo=:none))
@test occursin(r"call void @llvm.trap\(\)\s+unreachable", ir)

# boxed values are passed as tracked pointers
@llvmgenerated builder function lg_boxed(x::String)::String
    x
end
@test lg_boxed("foo") === "foo"

# arguments with a write-only name
@llvmgenerated builder function lg_underscore(_::Int, x::Int, __)::Int
    x
end
@test lg_underscore(1, 2, 3) === 2

# default arguments
@llvmgenerated builder function lg_default(x::Int, ::Val{N}=Val(1))::Int where {N}
    add!(builder, x, ConstantInt(N))
end
@test lg_default(1) === 2
@test lg_default(1, Val(2)) === 3

# static parameters are bound to their value, or to what Julia passes to generators for
# unbound ones (a `TypeVar`, but something else on Julia 1.14)
@llvmgenerated builder function lg_sparams(x::T, ::Val{N})::T where {T<:Integer,N}
    @test T === Int
    @test N === 3
    f = () -> T
    @test f() === Int
    x
end
@test lg_sparams(42, Val(3)) === 42
@generated gen_unbound(x::Union{T,Nothing}) where {T} = typeof(T)
@llvmgenerated builder function lg_unbound(x::Union{T,Nothing})::Nothing where {T}
    @test typeof(T) === gen_unbound(nothing)
    nothing
end
@test lg_unbound(nothing) === nothing

# the body is compiled once, and not for every specialization
@llvmgenerated builder function lg_compile(x::T, ::Val{N}, rest...)::T where {T,N}
    x
end
compile_time(lg_compile, Tuple{Int, Val{1}})
@test compile_time(lg_compile, Tuple{Int32, Val{2}}) == 0
@test compile_time(lg_compile, Tuple{UInt8, Val{:x}}) == 0
@test compile_time(lg_compile, Tuple{UInt8, Val{:x}, Int, Nothing}) == 0
@test lg_compile(UInt8(42), Val(:x), 1, nothing) === UInt8(42)

# IR is verified as llvmcall sees it, after upgrading outdated constructs
@llvmgenerated builder function lg_upgraded()::Int32
    ft = LLVM.FunctionType(LLVM.Int32Type())
    decl = LLVM.Function(current_module(builder), "lg_readnone_decl", ft)
    push!(decl.function_attributes, EnumAttribute("readnone", 0))
    ConstantInt(Int32(42))
end
@test lg_upgraded() === Int32(42)

"docstring for lg_documented"
@llvmgenerated builder function lg_documented(x::Int)::Int
    x
end
@test occursin("docstring for lg_documented", string(@doc lg_documented))

# errors during generation
@llvmgenerated builder function lg_wrong_type(x::Int)::Int32
    x
end
@test_throws "the body returned a value of type i64, but return type Int32 lowers to i32" lg_wrong_type(1)
@llvmgenerated builder function lg_wrong_void(x::Int)::Nothing
    x
end
@test_throws "the body should return `nothing`" lg_wrong_void(1)
@llvmgenerated builder function lg_invalid()::Nothing
    br!(builder, BasicBlock(current_function(builder), "unterminated"))
end
@test_throws "generated invalid LLVM IR" lg_invalid()
@llvmgenerated builder function lg_llvm_type(x::Int)::(LLVM.Int32Type())
    x
end
err = @dispose ctx=Context() begin
    try lg_llvm_type(1) catch err; err end
end
# the message shouldn't refer to the type, whose context has been disposed of
@test err isa ArgumentError && err.msg isa String &&
      occursin("return type IntegerType(i32) is not a type", err.msg)

# errors during macro expansion
@test_throws "requires a return type annotation" @eval @llvmgenerated b function lg_bad(x) end
@test_throws "keyword arguments are not supported" @eval @llvmgenerated b function lg_bad(x; y)::Nothing end
@test_throws "conflicts with the name of the builder" @eval @llvmgenerated b function lg_bad(b)::Nothing end
@test_throws "expects the name of the builder" @eval @llvmgenerated function lg_bad(b)::Nothing end
@test_throws "typed callable receivers are not supported" @eval @llvmgenerated b function (::LGCallable)(x::Int)::Int x end

# the functional interface, evaluating arguments even when they aren't passed
counter = Ref(0)
@eval lg_expr(x) = $(generate_llvmcall(Int, Tuple{Nothing, Int}, :($counter[] += 1; nothing), :x) do builder, n, x
    @test n === nothing
    x
end)
@test lg_expr(42) === 42
@test counter[] == 1
@eval lg_order(x) = $(generate_llvmcall(Int, Tuple{Int,Int}, :x, :(x = 2)) do builder, x, y
    x
end)
@test lg_order(1) === 1
@eval lg_undef() = $(generate_llvmcall(Nothing, Tuple{Nothing}, :lg_undefined_variable) do builder, x
    nothing
end)
@test_throws UndefVarError lg_undef()
@eval lg_globalref() = $(generate_llvmcall(Nothing, Tuple{Nothing}, GlobalRef(Main, :lg_missing_global)) do builder, x
    nothing
end)
@test_throws UndefVarError lg_globalref()

end

@testset "asmcall" begin

# only asm

a1() = @asmcall("nop")
@test a1() === nothing

a2() = @asmcall("nop", Nothing)
@test a2() === nothing

a3() = @asmcall("nop", Nothing, Tuple{})
@test a3() === nothing

# asm + constraints

b1() = @asmcall("nop", "")
@test b1() === nothing

b2() = @asmcall("nop", "", Nothing)
@test b2() === nothing

b3() = @asmcall("nop", "", Nothing, Tuple{})
@test b3() === nothing

# asm + constraints + side-effects

c1() = @asmcall("nop", "", false)
@test c1() === nothing

c2() = @asmcall("nop", "", false, Nothing)
@test c2() === nothing

c3() = @asmcall("nop", "", false, Nothing, Tuple{})
@test c3() === nothing

if Sys.ARCH == :x86 || Sys.ARCH == :x86_64

# arguments

d1(a) = @asmcall("bswap \$0", "=r,0", Int32, Tuple{Int32}, a)
@test d1(Int32(1)) == Int32(16777216)

# single output as a 1-element Tuple (Julia lowers this to [1 x T], so the
# scalar asm result needs to be reshaped into the array)

d2(a) = @asmcall("bswap \$0", "=r,0", Tuple{Int32}, Tuple{Int32}, a)
@test d2(Int32(1)) === (Int32(16777216),)

# multiple output registers

e1() = @asmcall("mov \$\$1, \$0; mov \$\$2, \$1;", "=r,=r", Tuple{Int16,Int32})
@test e1() == (Int16(1), Int32(2))

# homogeneous-bitwidth tuples (Julia lowers these to [N x T] arrays — the asm
# call still returns a struct, so the bridge must reshape it).

e2() = @asmcall("mov \$\$1, \$0; mov \$\$2, \$1;", "=r,=r", Tuple{Int32,Int32})
@test e2() == (Int32(1), Int32(2))

e3() = @asmcall("mov \$\$1, \$0; mov \$\$2, \$1;", "=r,=r", Tuple{UInt32,UInt32})
@test e3() == (UInt32(1), UInt32(2))

e4() = @asmcall("mov \$\$1, \$0; mov \$\$2, \$1; mov \$\$3, \$2; mov \$\$4, \$3;",
                "=r,=r,=r,=r", NTuple{4,Int32})
@test e4() == (Int32(1), Int32(2), Int32(3), Int32(4))

# multi-output with input operands

e5(x) = @asmcall("mov \$2, \$0; mov \$2, \$1;", "=r,=r,r", true,
                 Tuple{Int32,Int32}, Tuple{Int32}, x)
@test e5(Int32(7)) == (Int32(7), Int32(7))

# multi-output with input + per-output computation.

e6(x) = @asmcall("mov \$2, \$0; lea 10(\$2), \$1;", "=r,=r,r", true,
                 Tuple{Int32,Int32}, Tuple{Int32}, x)
@test e6(Int32(12)) == (Int32(12), Int32(22))

e7(x) = @asmcall("mov \$2, \$0; mov \$2, \$1;", "=r,=r,r", true,
                 Tuple{Int32,Int32}, Tuple{Int32}, x)
let ir = sprint(io -> code_llvm(io, e7, Tuple{Int32}))
    @test occursin(r"call \{ i32, i32 \} asm", ir)
    @test !occursin(r"call \[2 x i32\] asm", ir)
# generating the IR doesn't compile code for every assembly string or type
asm_sig(asm, T, attributes) =
    Tuple{Val{Symbol(asm)}, Val{Symbol("=r,0")}, Val{false}, Val{attributes}, Val{T},
          Val{Tuple{T}}, T}
compile_time(LLVM.Interop._asmcall, asm_sig("# nop", Int, (:convergent,)))
@test compile_time(LLVM.Interop._asmcall,
                   asm_sig("# nop 2", Int32, (:nomerge, :nounwind))) == 0

end

# tuples of VecElements lower to a single vector output

g1(x) = @asmcall("paddd \$1, \$0", "=x,x,0", NTuple{4,VecElement{Int32}},
                 Tuple{NTuple{4,VecElement{Int32}},NTuple{4,VecElement{Int32}}}, x, x)
let v = ntuple(i -> VecElement(Int32(i)), 4)
    @test g1(v) == ntuple(i -> VecElement(Int32(2i)), 4)
end

# TODO: alternative test snippets for other platforms

end

# attributes on the call

@eval const asm_attributes = (:convergent, :nomerge)
h1() = @asmcall("nop"; attributes=(:convergent,))
h2(x) = @asmcall("nop", "=r,0", true, Int, Tuple{Int}, x; attributes=asm_attributes)
@test h1() === nothing
@test h2(42) === 42

# the attributes of the only call to `nop` in the IR of a function
function asm_attributes_of(f, tt)
    ir = sprint(io -> code_llvm(io, f, tt; raw=true, dump_module=true, optimize=false))
    opaque_pointers = !supports_typed_ptrs
    @dispose ctx=Context(; opaque_pointers) mod=parse(LLVM.Module, ir) begin
        calls = [inst for g in mod.functions for bb in g.blocks for inst in bb.instructions
                 if inst isa LLVM.CallInst && inst.called_operand isa InlineAsm &&
                    occursin("nop", string(inst.called_operand))]
        sort!([attr.kind for attr in only(calls).function_attributes])
    end
end
@test asm_attributes_of(a1, Tuple{}) == []
@test asm_attributes_of(h1, Tuple{}) == [:convergent]
@test asm_attributes_of(h2, Tuple{Int}) == [:convergent, :nomerge]

for (attributes, msg) in ((:convergent, "tuple of symbols"),
                          ((:convergnet,), "Unknown attribute kind"),
                          ((:alignstack,), "takes a value"))
    f = @eval () -> @asmcall("nop"; attributes=$(QuoteNode(attributes)))
    @test_throws ArgumentError f()
    @test_throws msg f()
end
@test_throws "only supports" @macroexpand @asmcall("nop"; attribute=(:convergent,))
@test_throws "only supports" @macroexpand @asmcall("nop"; attributes=(), attributes=())

# aggregate operands are rejected before code generation

bad_asm_argument(t) = @asmcall("mov \$1, \$0", "=r,r", Int, Tuple{Tuple{Int,Int}}, t)

struct AsmPair
    a::Int
    b::Int
end
bad_asm_return() = @asmcall("mov \$\$1, \$0; mov \$\$2, \$1;", "=r,=r", AsmPair)

bad_asm_return_element() =
    @asmcall("mov \$\$1, \$0; mov \$\$2, \$1;", "=r,=r", Tuple{Int,Tuple{Int,Int}})

function check_asmcall_error(f, location, julia_type)
    err = try
        f()
    catch err
        err
    end
    @test err isa ArgumentError
    err isa ArgumentError || return
    @test occursin("@asmcall $location must lower to an LLVM scalar or vector type", err.msg)
    @test occursin(julia_type, err.msg)
end

check_asmcall_error(() -> bad_asm_argument((1, 2)), "argument 1", "Tuple{Int")
check_asmcall_error(bad_asm_return, "return value", "AsmPair")
check_asmcall_error(bad_asm_return_element, "return value element 2", "Tuple{Int")

@testset "macro hygiene" begin
    mod = @eval module $(gensym())
        module Inner
            using LLVM, LLVM.Interop
        end

        foo() = Inner.@asmcall("nop")

        const attributes = (:convergent,)
        bar() = Inner.@asmcall("nop"; attributes=attributes)
    end

    @test mod.foo() === nothing
    @test mod.bar() === nothing
end

end

function test_module()
    mod = LLVM.Module("test")
    ft = LLVM.FunctionType(LLVM.VoidType())
    fn = LLVM.Function(mod, "SomeFunction", ft)

    @dispose builder=IRBuilder() begin
        entry = BasicBlock(fn, "entry")
        position!(builder, LLVM.at_end(entry))

        ret!(builder)
    end

    return mod
end

@testset "passes" begin
    @dispose ctx=Context() mod=test_module() begin
        # by string
        @test run!("julia", mod) === nothing

        # by object
        @test run!(JuliaPipeline(), mod) === nothing

        # by object with options
        pipeline = JuliaPipeline(opt_level=2)
        @test run!(pipeline, mod) === nothing

        if VERSION >= v"1.12.0-DEV.1029" ||         # JuliaLang/julia#55407
           (v"1.11.0-rc3" <= VERSION < v"1.12-")    # backport
            pipeline = JuliaPipeline(opt_level=3, enable_vector_pipeline=false)
            @test run!(pipeline, mod) === nothing
            # TODO: check that the vector pipeline didn't run

            pipeline = JuliaPipeline(enable_early_simplifications=false,
                                     enable_early_optimizations=false)
            @test contains(string(pipeline), "no_enable_early_simplifications")
            @test contains(string(pipeline), "no_enable_early_optimizations")
        end
    end
end

@testset "intrinsics" begin
    @test assume(true) === nothing
    @test assume() do
        true
    end === nothing
    @test assume(rand()) do x
        0 <= x <= 1
    end isa Float64
end

using Core: LLVMPtr

@testset "pointer operations" begin
    a = LLVMPtr{Int,0}(0)
    b = LLVMPtr{Int,0}(1)
    c = LLVMPtr{UInt,0}(0)
    d = LLVMPtr{UInt,0}(1)
    e = LLVMPtr{Int,1}(0)
    f = LLVMPtr{Int,1}(1)

    @test UInt(a) == 0
    @test UInt(f) == 1

    @test isequal(a,a)
    @test !isequal(a,b)
    @test !isequal(a,c)
    @test !isequal(a,d)
    @test !isequal(a,e)
    @test !isequal(a,f)

    @test a == a
    @test a != b
    @test a == c
    @test a != d
    @test a != e
    @test a != f

    @test a < b
    @test a < d
    @test_throws MethodError a < f

    @test b - a == 1
    @test d - a == 1
    @test_throws MethodError  f - a

    @test a + 1 == b
    @test c + 1 == d
    @test e + 1 == f

    @test b - 1 == a
    @test d - 1 == c
    @test f - 1 == e

    # ensure pointer arithmetic doesn't perform addrspacecasts
    ir = sprint(io->code_llvm(io, +, Tuple{typeof(e), Int}; optimize=false, dump_module=true))
    @test !occursin(r"addrspacecast", ir)
    ir = sprint(io->code_llvm(io, -, Tuple{typeof(e), Int}; optimize=false, dump_module=true))
    @test !occursin(r"addrspacecast", ir)
end

@testset "unsafe_load" begin
    a = Int64[1]
    ptr = reinterpret(Core.LLVMPtr{Int64,0}, pointer(a))
    @test unsafe_load(ptr) == 1
    @test unsafe_store!(ptr, 2) === ptr  # like Base, returns the pointer
    @test unsafe_load(ptr) == 2

    ir = sprint(io->code_llvm(io, unsafe_load, Tuple{typeof(ptr)}))
    if Sys.iswindows() && Sys.WORD_SIZE == 32
        # FIXME: Win32 nightly emits a i64*, even though bitstype_to_llvm uses T_int8
        @test_broken contains(ir, r"@julia_unsafe_load_\d+\(i8\*")
    else
        if supports_typed_ptrs
            @test contains(ir, r"@julia_unsafe_load_\d+\(i8\*")
        else
            @test contains(ir, r"@julia_unsafe_load_\d+\(ptr")
        end
    end
    if supports_typed_ptrs
        @test contains(ir, r"load i64, i64\* %.+?, align 1")
    else
        @test contains(ir, r"load i64, ptr %.+?, align 1")
    end
    ir = sprint(io->code_llvm(io, unsafe_load, Tuple{typeof(ptr), Int, Val{4}}))
    if supports_typed_ptrs
        @test contains(ir, r"load i64, i64\* %.+?, align 4")
    else
        @test contains(ir, r"load i64, ptr %.+?, align 4")
    end

    # alignment must be a power of 2 (LLVM requirement)
    @test_throws "power of 2" unsafe_load(ptr, 1, Val(3))
    @test_throws "power of 2" unsafe_store!(ptr, Int64(0), 1, Val(6))

    # volatile accesses
    @test volatile_load(ptr) == 2
    @test volatile_store!(ptr, 3) === ptr
    @test volatile_load(ptr, 1, Val(8)) == 3
    @test a[1] == 3
    ir = sprint(io->code_llvm(io, volatile_load, Tuple{typeof(ptr), Int, Val{8}}))
    @test contains(ir, r"load volatile i64, (i64\*|ptr) %.+?, align 8")
    ir = sprint(io->code_llvm(io, volatile_store!, Tuple{typeof(ptr), Int64}))
    @test contains(ir, r"store volatile i64 %.+?, (i64\*|ptr) %.+?, align 1")
    ir = sprint(io->code_llvm(io, unsafe_load, Tuple{typeof(ptr)}))
    # (coverage instrumentation uses volatile accesses too, of constant addresses)
    @test !contains(ir, r"load volatile i64, (i64\*|ptr) %")
    @test_throws "power of 2" volatile_load(ptr, 1, Val(3))
end

@testset "pointer access in a nonzero address space" begin
    P = Core.LLVMPtr{Float16,3}
    @test only(code_lowered(LLVM.Interop._pointerref, Tuple{P,Int,Val{1},Val{false}};
                            generated=true)) isa Core.CodeInfo
    @test only(code_lowered(LLVM.Interop._pointerset, Tuple{P,Float16,Int,Val{1},Val{false}};
                            generated=true)) isa Core.CodeInfo
end

@testset "unsigned index extension" begin
    # `getelementptr` treats its index as signed, so an unsigned index narrower than the
    # pointer must be zero-extended. Sign-extending it sends indices above
    # typemax(signed(I)) to an address 2^(bits(I)-1) elements below the buffer.
    ptr = Core.LLVMPtr{Int8,0}

    for I in (UInt8, UInt16, UInt32)
        ir = sprint(io->code_llvm(io, unsafe_load, Tuple{ptr, I}))
        @test contains(ir, r"\bzext i\d+ .+ to i64")
        @test !contains(ir, r"\bsext i\d+ .+ to i64")
    end

    # signed indices are unaffected: sign extension is the correct widening
    for I in (Int8, Int16, Int32)
        ir = sprint(io->code_llvm(io, unsafe_load, Tuple{ptr, I}))
        @test contains(ir, r"\bsext i\d+ .+ to i64")
    end

    # 64-bit indices need no extension at all
    for I in (UInt64, Int64)
        ir = sprint(io->code_llvm(io, unsafe_load, Tuple{ptr, I}))
        @test !contains(ir, r"\b[sz]ext i\d+ .+ to i64")
    end

    # like Base's `unsafe_load` for `Ptr`, indices that do not fit in `Int` are an error
    # rather than silently wrapping around
    @test_throws InexactError unsafe_load(ptr(0), typemax(UInt))
    @test_throws InexactError unsafe_store!(ptr(0), Int8(0), typemax(UInt))

    # an index whose high bit is set after the -1 must still address forwards.
    # the pointer sits at the midpoint so a sign-extended offset stays in bounds.
    for I in (UInt8, UInt16)
        half = 1 << (8*sizeof(I) - 1)
        buf = zeros(Int8, 2half + 2)
        buf[1], buf[2half + 1] = 9, 3
        GC.@preserve buf begin
            p = reinterpret(Core.LLVMPtr{Int8,0}, pointer(buf) + half)
            @test unsafe_load(p, I(half + 1)) == 3
            unsafe_store!(p, Int8(5), I(half + 1))
            @test buf[2half + 1] == 5
            @test buf[1] == 9
        end
    end
end

@testset "reinterpret with addrspacecast" begin
    ptr = reinterpret(Core.LLVMPtr{Int64, 4}, 0)
    for eltype_dest in (Int64, Int32), AS_dest in (4, 3)
        T_dest = Core.LLVMPtr{eltype_dest, AS_dest}
        ir = sprint(io->code_llvm(io, LLVM.Interop.addrspacecast, Base.typesof(T_dest, ptr)))
        if supports_typed_ptrs
            if AS_dest == 3
                @test contains(ir, r"addrspacecast i8 addrspace\(4\)\* %.+? to i8 addrspace\(3\)\*")
            else
                @test !contains(ir, r"addrspacecast i8 addrspace\(4\)\* %.+? to i8 addrspace\(3\)\*")
            end
        else
            if AS_dest == 3
                @test contains(ir, r"addrspacecast ptr addrspace\(4\) %.+? to ptr addrspace\(3\)")
            else
                @test !contains(ir, r"addrspacecast ptr addrspace\(4\) %.+? to ptr addrspace\(3\)")
            end
        end
    end
end

@testset "reinterpret(Nothing, nothing)" begin
    ptr = reinterpret(Core.LLVMPtr{Nothing,0}, C_NULL)
    @test unsafe_load(ptr) === nothing
end

@testset "TBAA" begin
    load(ptr) = unsafe_load(ptr)
    store(ptr) = unsafe_store!(ptr, 0)

    for f in (load, store)
        ir = sprint(io->code_llvm(io, f,
                                  Tuple{Core.LLVMPtr{Float32,1}};
                                  dump_module=true, raw=true))
        @test occursin("custom_tbaa_addrspace(1)", ir)

        # no TBAA on generic pointers
        ir = sprint(io->code_llvm(io, f,
                                  Tuple{Core.LLVMPtr{Float32,0}};
                                  dump_module=true, raw=true))
        @test !occursin("custom_tbaa", ir)
    end
end

@testset "ghost values" begin
    @eval struct Singleton end

    ir = sprint(io->code_llvm(io, unsafe_load,
                              Tuple{Core.LLVMPtr{Singleton,0}}))
    @test occursin("ret void", ir)
    @test unsafe_load(reinterpret(Core.LLVMPtr{Singleton,0}, C_NULL)) === Singleton()

    ir = sprint(io->code_llvm(io, unsafe_store!,
                              Tuple{Core.LLVMPtr{Singleton,0},
                              Singleton}))
    @test !occursin("\bstore\b", ir)
end

# generating the IR doesn't compile code for every intrinsic or type
tcc_sig(T) = Tuple{Val{Symbol("llvm.bitreverse.i$(8sizeof(T))")}, Type{T}, Type{Tuple{T}}, T}
# (on Julia 1.14, signatures with `Type{T}` aren't dispatch tuples anymore, and
#  `code_lowered` doesn't expand generators for them)
if Base.isdispatchtuple(tcc_sig(Int64))
    compile_time(LLVM.Interop._typed_llvmcall, tcc_sig(Int64))
    # (the compile time is process-wide and occasionally includes incidental compilation,
    #  which made this test flaky on CI, so allow one of several fresh types to compile
    #  nothing; a generator that compiles code for every type still fails)
    @test any(T -> compile_time(LLVM.Interop._typed_llvmcall, tcc_sig(T)) == 0,
              (Int32, Int16, UInt8))
end

if supports_typed_ptrs
    @testset "type-preserving ccall" begin
        # NOTE: the auto-upgrader will remangle these intrinsics, but only if they were
        #       specified in the first place (`if Name.startswith("ptr.annotation.")`)
        annotated(ptr::Ptr{T}) where {T} = @typed_ccall("llvm.ptr.annotation.p0i64", llvmcall, Ptr{T}, (Ptr{T}, Ptr{Int8}, Ptr{Int8}, Int32), ptr, C_NULL, C_NULL, 0)

        ir = sprint(io->code_llvm(io, annotated, Tuple{Ptr{Float64}}))
        @test occursin("double* @llvm.ptr.annotation.p0f64(double*", ir)

        annotated(ptr::LLVMPtr{T}) where {T} = @typed_ccall("llvm.ptr.annotation.p0i64", llvmcall, LLVMPtr{T,1}, (LLVMPtr{T,1}, Ptr{Int8}, Ptr{Int8}, Int32), ptr, C_NULL, C_NULL, 0)

        ir = sprint(io->code_llvm(io, annotated, Tuple{LLVMPtr{Float64,1}}))
        @test occursin("double addrspace(1)* @llvm.ptr.annotation.p1f64(double addrspace(1)*", ir)

        # test return nothing
        LLVM.Interop.@typed_ccall("llvm.donothing", llvmcall, Cvoid, ())

        # test return Bool
        expect_bool(val, expected_val) = LLVM.Interop.@typed_ccall("llvm.expect.i1", llvmcall, Bool, (Bool,Bool), val, expected_val)
        @test expect_bool(true, false)

        # test return non-special type
        expect_int(val, expected_val) = LLVM.Interop.@typed_ccall("llvm.expect.i64", llvmcall, Int, (Int,Int), val, expected_val)
        @test expect_int(42, 0) == 42

        # test passing constant values
        let
            a = [42]
            b = [0]
            memcpy(dst, src, len) = LLVM.Interop.@typed_ccall("llvm.memcpy.p0.p0.i64", llvmcall, Cvoid, (Ptr{Int}, Ptr{Int}, Int, Bool), dst, src, len, Val(false))
            memcpy(b, a, 1)
            @test b == [42]

            const_bool_false = memcpy
            ir = sprint(io->code_llvm(io, memcpy, Tuple{Vector{Int}, Vector{Int}, Int}))
            @test occursin(r"call void @llvm.memcpy.p0i64.p0i64.i64\(i64\* .+, i64\* .+, i64 .+, i1 false\)", ir)

            const_bool_true(dst, src, len) = LLVM.Interop.@typed_ccall("llvm.memcpy.p0.p0.i64", llvmcall, Cvoid, (Ptr{Int}, Ptr{Int}, Int, Bool), dst, src, len, Val(true))
            ir = sprint(io->code_llvm(io, const_bool_true, Tuple{Vector{Int}, Vector{Int}, Int}))
            @test occursin(r"call void @llvm.memcpy.p0i64.p0i64.i64\(i64\* .+, i64\* .+, i64 .+, i1 true\)", ir)

            const_ptrs(len) = LLVM.Interop.@typed_ccall("llvm.memcpy.p0.p0.i64", llvmcall, Cvoid, (Ptr{Int}, Ptr{Int}, Int, Bool), Val(Ptr{Int}(0)), Val(Ptr{Int}(1)), len, Val(true))
            ir = sprint(io->code_llvm(io, const_ptrs, Tuple{Int}))
            @test occursin(r"call void @llvm.memcpy.p0i64.p0i64.i64\(i64\* null, i64\* inttoptr \(i64 1 to i64\*\), i64 .+, i1 true\)", ir)

            const_llvmptrs(len) = LLVM.Interop.@typed_ccall("llvm.memcpy.p0.p0.i64", llvmcall, Cvoid, (LLVMPtr{Int,0}, LLVMPtr{Int,0}, Int, Bool), Val(LLVMPtr{Int,0}(0)), Val(LLVMPtr{Int,0}(1)), len, Val(true))
            ir = sprint(io->code_llvm(io, const_llvmptrs, Tuple{Int}))
            @test occursin(r"call void @llvm.memcpy.p0i64.p0i64.i64\(i64\* null, i64\* inttoptr \(i64 1 to i64\*\), i64 .+, i1 true\)", ir)

            const_int(dst, src) = LLVM.Interop.@typed_ccall("llvm.memcpy.p0.p0.i64", llvmcall, Cvoid, (Ptr{Int}, Ptr{Int}, Int, Bool), dst, src, Val(999), Val(false))
            ir = sprint(io->code_llvm(io, const_int, Tuple{Vector{Int}, Vector{Int}}))
            @test occursin(r"call void @llvm.memcpy.p0i64.p0i64.i64\(i64\* .+, i64\* .+, i64 999, i1 false\)", ir)
        end
    end
else
    @testset "type-preserving ccall" begin
        # NOTE: the auto-upgrader will remangle these intrinsics, but only if they were
        #       specified in the first place (`if Name.startswith("ptr.annotation.")`)
        annotated(ptr::Ptr{T}) where {T} = @typed_ccall("llvm.ptr.annotation.p0", llvmcall, Ptr{T}, (Ptr{T}, Ptr{Int8}, Ptr{Int8}, Int32), ptr, C_NULL, C_NULL, 0)

        ir = sprint(io->code_llvm(io, annotated, Tuple{Ptr{Float64}}))
        if LLVM.version() >= v"16"
            @test occursin("ptr @llvm.ptr.annotation.p0.p0(ptr", ir)
        else
            @test occursin("ptr @llvm.ptr.annotation.p0(ptr", ir)
        end

        annotated(ptr::LLVMPtr{T}) where {T} = @typed_ccall("llvm.ptr.annotation.p0", llvmcall, LLVMPtr{T,1}, (LLVMPtr{T,1}, Ptr{Int8}, Ptr{Int8}, Int32), ptr, C_NULL, C_NULL, 0)

        ir = sprint(io->code_llvm(io, annotated, Tuple{LLVMPtr{Float64,1}}))
        if LLVM.version() >= v"16"
            @test occursin("ptr addrspace(1) @llvm.ptr.annotation.p1.p0(ptr addrspace(1)", ir)
        else
            @test occursin("ptr addrspace(1) @llvm.ptr.annotation.p1(ptr addrspace(1)", ir)
        end

        # test return nothing
        LLVM.Interop.@typed_ccall("llvm.donothing", llvmcall, Cvoid, ())

        # test return Bool
        expect_bool(val, expected_val) = LLVM.Interop.@typed_ccall("llvm.expect.i1", llvmcall, Bool, (Bool,Bool), val, expected_val)
        @test expect_bool(true, false)

        # test return non-special type
        expect_int(val, expected_val) = LLVM.Interop.@typed_ccall("llvm.expect.i64", llvmcall, Int, (Int,Int), val, expected_val)
        @test expect_int(42, 0) == 42

        # test passing constant values
        let
            a = [42]
            b = [0]
            memcpy(dst, src, len) = LLVM.Interop.@typed_ccall("llvm.memcpy.p0.p0.i64", llvmcall, Cvoid, (Ptr{Int}, Ptr{Int}, Int, Bool), dst, src, len, Val(false))
            memcpy(b, a, 1)
            @test b == [42]

            const_bool_false = memcpy
            ir = sprint(io->code_llvm(io, memcpy, Tuple{Vector{Int}, Vector{Int}, Int}))
            @test occursin(r"call void @llvm.memcpy.p0.p0.i64\(ptr .+, ptr .+, i64 .+, i1 false\)", ir)

            const_bool_true(dst, src, len) = LLVM.Interop.@typed_ccall("llvm.memcpy.p0.p0.i64", llvmcall, Cvoid, (Ptr{Int}, Ptr{Int}, Int, Bool), dst, src, len, Val(true))
            ir = sprint(io->code_llvm(io, const_bool_true, Tuple{Vector{Int}, Vector{Int}, Int}))
            @test occursin(r"call void @llvm.memcpy.p0.p0.i64\(ptr .+, ptr .+, i64 .+, i1 true\)", ir)

            const_ptrs(len) = LLVM.Interop.@typed_ccall("llvm.memcpy.p0.p0.i64", llvmcall, Cvoid, (Ptr{Int}, Ptr{Int}, Int, Bool), Val(Ptr{Int}(0)), Val(Ptr{Int}(1)), len, Val(true))
            ir = sprint(io->code_llvm(io, const_ptrs, Tuple{Int}))
            @test occursin(r"call void @llvm.memcpy.p0.p0.i64\(ptr null, ptr inttoptr \(i64 1 to ptr\), i64 .+, i1 true\)", ir)

            const_llvmptrs(len) = LLVM.Interop.@typed_ccall("llvm.memcpy.p0.p0.i64", llvmcall, Cvoid, (LLVMPtr{Int,0}, LLVMPtr{Int,0}, Int, Bool), Val(LLVMPtr{Int,0}(0)), Val(LLVMPtr{Int,0}(1)), len, Val(true))
            ir = sprint(io->code_llvm(io, const_llvmptrs, Tuple{Int}))
            @test occursin(r"call void @llvm.memcpy.p0.p0.i64\(ptr null, ptr inttoptr \(i64 1 to ptr\), i64 .+, i1 true\)", ir)

            const_int(dst, src) = LLVM.Interop.@typed_ccall("llvm.memcpy.p0.p0.i64", llvmcall, Cvoid, (Ptr{Int}, Ptr{Int}, Int, Bool), dst, src, Val(999), Val(false))
            ir = sprint(io->code_llvm(io, const_int, Tuple{Vector{Int}, Vector{Int}}))
            @test occursin(r"call void @llvm.memcpy.p0.p0.i64\(ptr .+, ptr .+, i64 999, i1 false\)", ir)
        end
    end
end

@testset "type-preserving ccall with --check-bounds=no" begin
    # constant arguments have to stay constant when inference folds less
    script = julia_script(raw"""
        using InteractiveUtils
        f(dst, src, len) = LLVM.Interop.@typed_ccall("llvm.memcpy.p0.p0.i64", llvmcall, Cvoid, (Ptr{Int}, Ptr{Int}, Int, Bool), dst, src, len, Val(true))
        ir = sprint(io->code_llvm(io, f, Tuple{Vector{Int}, Vector{Int}, Int}))
        occursin(r"call void @llvm.memcpy.+i1 true\)", ir) || exit(1)
        occursin("apply_generic", ir) && exit(2)
        """)
    project = dirname(Base.active_project())
    @test success(`$(Base.julia_cmd()) --startup-file=no --check-bounds=no --project=$project -e $script`)
end

end
