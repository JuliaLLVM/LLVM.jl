# LLVM.jl release notes


## LLVM.jl v10.16

- Verifying a module, and writing or reading its bitcode, do not hold up garbage collection
  on other threads anymore. The warnings that LLVM reports while it reads bitcode are logged
  afterwards, so exceptions thrown by a logger now propagate out of `parse`. Reading bitcode
  lazily, or in a context with another diagnostic handler than LLVM.jl's, still holds up
  collections.


## LLVM.jl v10.15

- `@asmcall` can put function attributes on the call to the inline assembly, e.g.,
  `@asmcall("...", "", true; attributes=(:convergent, :nomerge))` for GPU instructions that
  a group of threads has to execute together.


## LLVM.jl v10.14

- `LLVM.emit` does not hold up garbage collection on other threads anymore while LLVM
  generates code. The warnings, remarks and notes that LLVM reports meanwhile are logged
  afterwards. Contexts with another diagnostic handler than LLVM.jl's, and passes that
  generate code while optimization remarks are collected, still hold up collections.


## LLVM.jl v10.13

- `LLVM.InitializeAllTargets` and the other functions that initialize a component of all
  back-ends take the library to do so for as an optional argument.
- Code that sets up Julia's LLVM, e.g., by registering targets or defining symbols in its
  JIT, can be part of applications compiled into trimmed executables (`juliac
  --trim=safe`), on Julia 1.12 and later. It cannot run there, as these executables do not
  include Julia's LLVM.


## LLVM.jl v10.12

- Julia callbacks that LLVM calls during an operation started from Julia run in the world
  of the code that started it, instead of in the latest world: custom passes and the
  parsers of their options, the hooks of a custom target transform info (also when
  checking which hooks it overrides), the type mapper and materializer of the value
  mapping and cloning functions, the function that a `ThreadSafeModule` is called with,
  and the object linking layer creator of an `LLJIT`. A compiler that runs in an older
  world, e.g., using `Base.invoke_in_world`, so that packages loaded later cannot
  invalidate or change it, now also runs its passes in that world. As a result, methods
  defined after the caller started, e.g., by `include_string` in the same top-level
  expression, are not visible to these callbacks anymore. Optimization remarks are still
  reported in the latest world, like the callbacks that ORC calls when it materializes
  code (definition generators, materialization units and IR transforms).


## LLVM.jl v10.11

- `LLVM.index_type(dl[, addrspace])` returns the integer type that LLVM uses for the offset
  arithmetic of `getelementptr` instructions on pointers in an address space, like C++'s
  `DataLayout::getIndexType`. It differs from `intptr` when the data layout gives the
  address space an index narrower than its pointers, e.g., the 32-bit offsets of AMDGPU's
  160-bit buffer fat pointers.


## LLVM.jl v10.10

- Applications compiled into trimmed executables (`juliac --trim=safe`) can use LLVM at run
  time, e.g., to parse a module, run a pipeline of LLVM's passes on it and print it. These
  executables do not include Julia's LLVM, so they need to bring a standalone library, like
  that of LLVMGPU_jll (which `juliac` bundles as an artifact), register it using
  `LLVM.register_library!`, and select it using `LLVM.library!`, which trimmed executables
  only support from Julia 1.14 on. Custom passes and custom target transform info still
  need dynamic dispatch, so applications that use them cannot be trimmed yet.
- The hooks of a custom target transform info that `run!` calls before running the passes
  (`flat_address_space`, `has_branch_divergence` and `is_single_threaded`) are called in
  the latest world, like the other hooks, which LLVM calls while it runs the passes.
  Before, they were called in the world of the caller of `run!`, which did not see methods
  defined since, even though they were used to decide which hooks the TTI overrides.
- `PassException(ex, bt)` only accepts a backtrace as returned by `catch_backtrace()`, no
  longer one processed into stack frames, and stores it unprocessed as its `bt` field. Its
  `processed_bt` property, which used to be a field, is computed from it when it is read.


## LLVM.jl v10.9

- In `strictfp` functions, `lower_atomic!`, `expand_to_cmpxchg!` and `expand_partword!`
  build the computation of an `atomicrmw` in constrained floating-point mode, e.g., with
  `llvm.experimental.constrained.fadd` for `fadd`, like LLVM's own lowering and
  expansions: from LLVM 17 on for `lower_atomic!` and `expand_to_cmpxchg!`, and from LLVM
  19 on for `expand_partword!`.
- `lower_atomic!(inst; use_llvm=true)` lowers an atomic instruction with LLVM's own
  `lowerAtomicRMWInst` or `lowerAtomicCmpXchgInst`, like LLVM's passes do, instead of
  preserving the alignment and volatility of the instruction. The result depends on the
  version of LLVM.


## LLVM.jl v10.8

- `convert(LLVMType, T)` of `LLVM.Interop` works in a context of any LLVM library. Julia's
  code generator lowers the type with Julia's LLVM, after which it is rebuilt in the active
  context. In a context with typed pointers, types that contain pointers require Julia's
  LLVM to support typed pointers too (LLVM 16 or older).

- `LLVM.processors(sti)` lists the processors that the target of a subtarget knows about,
  and `LLVM.isprocessor(sti, name)` checks a CPU name, like C++'s
  `MCSubtargetInfo::isCPUStringValid`. LLVM only warns about CPU names that it doesn't
  know, and ignores them.

- `LLVM.clopts` throws an `LLVMException` when LLVM cannot parse the options, e.g., for an
  unknown option or an invalid value, which it used to ignore.

- `TargetMachine(t, triple; abi)` selects the target's ABI by name, like `llc -target-abi`
  (LLVM 18 and later).


## LLVM.jl v10.7

- `LLVM.pointer_alignment` returns an `Int64`, so that alignments of 2^31 and more don't
  overflow on 32-bit hosts.

- `flag_behavior(mod.flags, name)` returns the behavior of a module flag, including the
  `Max` and `Min` behaviors that the C API cannot represent, and `get(mod.flags, name,
  default)` looks up a flag that may be missing.

- `replace!(user.operands, old => new)` only sets the operands that change. It used to set
  all of them, which moved the uses of the unchanged operands to the front of their use
  lists.

- `InferAlignmentPass()` (LLVM 18 and later).

- `parse(LLVM.Module, ir; name)` and `parse(LLVM.Module, bitcode; name)` take the name of
  the input, like the file name that `opt` reads, which names the module. For textual IR,
  it is also the default `source_filename` and the file name in parser errors.

- The nodes of dominator and post-dominator trees can be accessed by indexing a tree with a
  basic block, `tree[bb]`, which returns a `DomTreeNode` (or `nothing` for a block that is
  not in the tree, like C++'s `DominatorTree::getNode`). Its properties `node.block`,
  `node.idom` and `node.children` walk the tree, and `dominates(tree, A, B)` compares two
  nodes.

- `LLVM.anchor(pos)` returns the object that an insertion point inserts before, or
  `nothing` at the end of the list, e.g., `LLVM.anchor(LLVM.after_phis(bb))` for C++'s
  `&*bb->getFirstInsertionPt()`.

- The constructors of the `select`, `extractelement`, `extractvalue` and cast instruction
  types create an instruction without an `IRBuilder`, like C++'s `SelectInst::Create`
  etc.: `LLVM.SelectInst(LLVM.before(inst), cond, a, b)`. Unlike the builder, they don't
  fold constant operands, and don't set a debug location. Without an insertion point, the
  instruction isn't inserted yet.

- `copy_attribute_list!(call, f)` replaces the attributes of a call site by those of a
  function or another call site, like C++'s `CallBase::setAttributes(f->getAttributes())`.


## LLVM.jl v10.6

- New wrappers of C++ APIs that passes written in Julia need, mostly to port LLVM passes
  (e.g., Julia's) faithfully:
  - data layouts: `dl.alloca_addrspace`, `LLVM.is_legal_integer(dl, width)`, and
    `LLVM.pointer_alignment(ptr, dl)` (`Value::getPointerAlignment`);
  - values and uses: `strip_inbounds_offsets(val)`, `is_used_by_metadata(val)`,
    `replace_uses!(user, from, to)` (`User::replaceUsesOfWith`), and `use.bundle_index`,
    the operand bundle of a call that a use is an input of;
  - calls: `call.called_function = f` (`CallBase::setCalledFunction`), which also changes
    the function type of the call, and `effective_memory_effects(call)`
    (`CallBase::getMemoryEffects`), which combines the effects of the call site (its
    `memory_effects`) with those of the called function and of its operand bundles;
  - building: `alignment_assumption!(builder, ptr, align)`, and a `signed` keyword for
    `intcast!`, to widen using a `zext` instead of a `sext`;
  - loops and dominance: `loop_id(loop)`, `loop_id!(loop, id)`, `start_location(loop)`,
    `isreachable(domtree, bb)`, and `dominates(domtree, inst, bb)`;
  - other: `MDTuple(ops; distinct=true)`, `named_value(mod, name)`
    (`Module::getNamedValue`), `bb.terminating_musttail_call`, and `LLVM.unsafe_destroy!`
    is now public.

- `clone_attributes_into!(new, old; value_map)` copies the attributes of a function, like
  C++'s `CloneFunctionAttributesInto`, and `remap_instructions!(f, vmap)` remaps the
  instructions of a function in place, like calling `ValueMapper::remapInstruction` and
  `remapDbgRecordRange` on each of them, with `identity_md=DILocation` for LLVM's
  `IdentityMD` predicate. With `move!` for the blocks, they move the body of a function to
  another one instead of cloning it, which keeps the instructions and the order of their
  uses.

- `bb.address_taken` is whether a `blockaddress` constant refers to a basic block, like
  C++'s `BasicBlock::hasAddressTaken`. From LLVM 23 on, a `blockaddress` is not a use of its
  block, so this can no longer be derived from the uses of the block.

- `add_to_link_order!(jd, other; exported_only=true)` appends the JITDylib `other` to the
  link order of `jd`, so that the code in `jd` can use the symbols of `other`.
  `remove_from_link_order!(jd, other)` removes it again, and `link_order!(jd, others)`
  replaces the link order. These also work for the JITDylibs of Julia's JIT.


## LLVM.jl v10.5

- `CaptureInfo` describes the `captures` attribute that replaces `nocapture` in LLVM 21.
  `EnumAttribute(CaptureInfo(:none))` marks a pointer parameter as not captured on any LLVM
  version, and `CaptureInfo(f.parameter_attributes[i])` decodes either attribute.

- `isscalable(typ)` returns whether the size of a type depends on `vscale`, like C++'s
  `Type::isScalableTy`. The size and offset queries of a `DataLayout` (`abi_size`,
  `storage_size`, `bit_size`, `offsetof`, `element_at`) throw an `ArgumentError` for such
  types, instead of aborting.
- `lifetime_start!(builder, ptr)` and `lifetime_end!(builder, ptr)` build calls to the
  `llvm.lifetime.start` and `llvm.lifetime.end` intrinsics, with the operands that the LLVM
  in use expects: LLVM 22 removed the size operand, which is derived from the `alloca` for
  older versions.


## LLVM.jl v10.4

- `cu.emission_kind` is the amount of debug info that a `DICompileUnit` emits, as a
  `LLVM.DebugEmissionKind.T`, e.g., `NoDebug` for the compile units that Julia's code
  generator creates without `-g`.
- `sp.linkage_name` is the linkage name of a `DISubprogram`, or `nothing` if it has none.
- `delete!(mod.metadata, name)` erases a named metadata node from a module.


## LLVM.jl v10.3

LLVM.jl can now use LLVM libraries other than Julia's, also several in one process. Many
new APIs cover what passes written in Julia need, such as the ports of Julia's C++ passes
in [JuliaIR.jl](https://github.com/JuliaLLVM/JuliaIR.jl).

### Multiple LLVM libraries

`deps/build_standalone.jl` builds a standalone library for LLVM 15 to 23 using
LLVM_full_jll. It contains LLVM and LLVMExtra, with LLVM's C++ symbols hidden, so that it
can be loaded next to Julia's LLVM. Register it under a name, and use it for a block of
code:

```julia
LLVM.register_library!(:llvm23, "/path/to/libLLVM-standalone-23.so")

LLVM.Context(library=:llvm23) do ctx
    LLVM.@dispose mod=parse(LLVM.Module, bitcode) begin
        LLVM.run!("default<O2>", mod)
    end
end
```

`LLVM.library!(lib) do ... end` selects a library for a block, without creating a context.
The `Context` do-block above also creates and activates a context, disposes it afterwards,
and restores the previous scope. For an existing context, `context!(ctx) do ... end`
selects both the context and its library. The plain `Context(library=...)` constructor
activates the context in that library's context stack, but does not switch the current
library.

Contexts, modules, target machines, pass builders and other objects that own LLVM
resources record their library (`mod.library`), and keep using it outside of the block.
Values, types and metadata remain lightweight wrappers: they must be used while their
library is the current one. Select a scope for a whole transformation; LLVM.jl cannot
always detect handles from different libraries being mixed. Objects of different libraries
cannot be combined; transfer IR as bitcode that the other version can read.
`LLVM.Interop` always generates code with Julia's LLVM, and `JuliaOJIT`, Julia's passes
and converting Julia types to LLVM types require it.

Intrinsic IDs also belong to a library and can differ between LLVM versions. Resolve
`Intrinsic("llvm.memcpy")` inside the selected scope, rather than storing IDs in global
constants during package precompilation. They can be retained for the transformation.

Version-dependent functionality, like properties (`hasproperty(inst, :nuw)`), passes and
types, follows the library in use. Downstream code should likewise check the version at
run time, with `LLVM.version(mod)` (for objects that record their library) or
`LLVM.version()` (the current library), rather than with `@static if`.

The `libLLVM` preference makes another library the default for the whole session.

`LLVM.API` now has a single set of wrappers for all supported versions of LLVM. Functions
that the version in use lacks throw an error when called, so `isdefined(LLVM.API,
:LLVMFoo)` no longer tells whether a function is available. Enums contain the values of
every version, e.g. `LLVM.Opcode.Br` next to `LLVM.Opcode.CondBr`; `LLVM.isavailable`
checks whether the version in use supports one. Enum values have the same number on every
version, which does not always match LLVM's C headers (value kinds, DWARF source
languages). `res/ABI.md` lists how the C APIs of the supported versions differ.

### APIs for writing LLVM passes

- **Pass infrastructure**: custom loop passes (`LoopPass`), which receive the loop's
  analyses, including MemorySSA in `loop-mssa` pipelines; `run!(pb, f, am)` runs a
  pipeline from within a custom function pass, sharing its analyses; `print_pipeline`
  prints a pipeline like `opt -print-pipeline-passes`; custom passes are reported under
  their own name (e.g. for `-print-before`); `FunctionPassManager(; eager_invalidate=true)`
  invalidates analyses after each function; `VectorCombinePass(; early=true)` only runs
  the folds meant for before vectorization (LLVM 16+).
- **Alias analysis**: an empty `AAManager` now disables alias analysis, instead of keeping
  LLVM's defaults; `TargetAA()` adds the target's alias analyses.
- **Optimization remarks**: `remark!` takes a do-block that only builds the message when
  the remark is wanted (`remark_enabled`), from strings and `key => value` arguments that
  LLVM renders as in its own passes. `RemarkFile` writes remarks to a file.
- **Analyses**: MemorySSA accesses (`memory_access`, `memory_accesses`, `live_on_entry`),
  updates (`MemorySSAUpdater`) and `verify`; the blocks of a loop in reverse post-order
  (`reverse_postorder(loop, li)`); `forget!` and `forget_loop_dispositions!` for scalar
  evolution; `is_safe_to_speculatively_execute`.
- **Transforms**: promote selected allocas to SSA values (`promote_mem_to_reg!`,
  `is_promotable`); find a simpler equivalent value without changing the IR
  (`simplify_instruction`); inline a single call (`inline!`, `inline_viability`); split
  blocks (`split_block!`, `split_block_and_insert_if_then_else!`, and branch weights for
  `split_block_and_insert_if_then!`). `ValueMap`, `map_value` and `map_metadata` help to
  rebuild IR with other types; `clone_into!` accepts and extends a `ValueMap`.
- **Instructions**: `rmw.binop = op` changes the operation of an `atomicrmw`;
  `iscommutative`; `supports_mmra` (LLVM 19+); `move!(inst, pos; debug_records=true)`
  moves an instruction together with its debug records; `drop_unknown_metadata!` and
  `copy_metadata!`; `Instruction(ce)` creates the instruction equivalent to a constant
  expression; `f.calls` views the `call`, `invoke` and `callbr` instructions in a function;
  `with_operand_bundles` recreates a call with other operand bundles;
  `shuffle.shuffle_mask` reads the mask of a `shufflevector`; the `nusw` and `nuw` flags of
  GEPs (LLVM 19+), also in `const_gep`, and `ce.inbounds` for GEP constant expressions.
- **Global values and constants**: `isinterposable`; COMDATs (`Comdat`, `gv.comdat`);
  `gv.dso_local`; `add_metadata!`, which keeps other attachments of the same kind; aliases
  without an aliasee; `LLVM.Function(mod, name, ft; addrspace)`; `copy_attributes!` for
  aliases and ifuncs; renaming struct types (`typ.name = ...`) and `isliteral`;
  `remangle_intrinsic`; `with_operands(ce, ops)`; `ConstantVector(elements)`;
  `DSOLocalEquivalent` and `NoCFIValue`.
- **Types**: `ScalableVectorType`, `TargetExtType` (LLVM 16+), `X86AMXType` and
  `X86MMXType` (before LLVM 20), which could not be wrapped before.
- **Targets**: `LLVM.Triple` interprets a target triple with LLVM (`arch`, `os`, `isx86`,
  ...), and `LLVM.SubtargetInfo` queries the features of a CPU (`hasfeature`,
  `hasfeatures`).

Common operations on IR objects whose type is only known at run time, like property
accesses, constructors that use the active context, attribute lookups and instruction
builders, dispatch less dynamically and allocate less, making them considerably faster.

### Other changes

- When a custom pass throws, the remaining optional passes and all custom passes are
  skipped, also in the enclosing pipeline of a nested `run!`.
- Pass execution activates the target's context and library for custom callbacks and
  nested pipelines, restoring the caller's scope afterwards. For a function target,
  select its library before calling `run!`, since function wrappers do not retain it.
- `DataLayout(jit)` uses the JIT's library even when another library is selected.
- `map_metadata(...; no_module_level_changes=true)` no longer traverses the unchanged
  metadata graph during preparation.
- `ConstantDataArray` and `ConstantDataVector` are subtypes of `ConstantData`, as in LLVM.
  Their `uses` and `users` are empty on LLVM 21+, which no longer tracks them.
- `call.called_operand = callee` accepts any pointer, not only one of the old callee's type.
- Instruction metadata with a single constant operand (e.g. `!{i64 1}`) is read and
  attached as metadata, and `get(inst.metadata, kind, default)` works.
- `Max` and `Min` module flags can be added and enumerated. Enumerating them used to abort
  on LLVM builds with assertions.
- Use `String(md)` to get the value of an `MDString`. `convert(String, md)` is deprecated,
  and will be removed in the next breaking release, as it invalidates compiled code in
  Base, which costs load time to packages that depend on LLVM.jl.
- `mod.source_filename` gets and sets the name of the source file of a module, which the
  `source_filename` line of textual IR records.
- `aggregate_element(c, index)` returns the element at a 0-based index of any constant of
  an array, structure or vector type, or `nothing` if LLVM doesn't know it, like C++'s
  `Constant::getAggregateElement`. Which constants have elements depends on the version of
  LLVM, e.g., vector splats can be a single `ConstantInt` or `ConstantFP` since LLVM 20.
- The `elements` property of constants also works for vector splats that are a single
  `ConstantInt`, `ConstantFP` or `PointerNull`, like the `zeroinitializer` of a
  floating-point or pointer vector since LLVM 23. For scalable vectors, it throws an
  `ArgumentError` rather than a `MethodError`.


## LLVM.jl v10.2

### Intrinsics

Overloaded intrinsics can now be declared from their base name and the function type of a
call to them: `LLVM.Function(mod, Intrinsic("llvm.powi"), ft)` declares `llvm.powi.f64.i32`
for `ft = double (double, i32)`, and `LLVM.overload_types(intr, ft)` returns the overload
types for a function type, or `nothing` if it isn't a valid signature of the intrinsic.


## LLVM.jl v10.1

LLVM 23 is supported. Its conditional and unconditional branch opcodes are exposed as
`LLVM.Opcode.CondBr` and `LLVM.Opcode.UncondBr`; both use `BrInst`.
Byte types and constants use `ByteType` and `ConstantByte`.
Size optimization pipelines (`Os`, `Oz`) were removed in LLVM 23; use `O2` with
`optsize` or `minsize` function attributes instead.

### Analyses

Custom passes written in Julia can now use LLVM's analyses. A function pass created with
`FunctionPass(name, callback; analyses=true)` receives the pipeline's
`FunctionAnalysisManager`, which returns analysis results by type (`am[DomTree]`), and
can return a `PreservedAnalyses` value (e.g. `PreservedAnalyses(CFGAnalyses)`) instead of
a boolean.

The new `LLVM.Analysis` vocabulary groups the analyses and the values they compute.
`ConstantRange` and `KnownBits` are immutable values that represent the possible values of
an integer, and use LLVM's implementation to compute with them (`r + s`,
`intersect_with(r, s)`, `binary_op(LLVM.Opcode.Mul, r, s; nsw=true)`, ...). Range
attributes can be created from, and read back as, a `ConstantRange` (`attr.value`).

LLVM's value tracking computes the range or known bits of an integer value, optionally
using the assumptions that hold at an instruction: `ConstantRange(v; at, assumptions,
domtree)` and `KnownBits(v; ...)`. The `AssumptionCache` of a function lists its
assumptions (`ac[v]` for those that affect a value), and new ones are registered with
`push!`. `is_valid_assume_for_context`, `is_guaranteed_not_to_be_poison` and
`program_undefined_if_poison` mirror the corresponding LLVM queries.

`LazyValueInfo` computes ranges at a point of the function, also using the conditions of
the branches that lead there: `ConstantRange(lvi, v; at=inst)`, on an edge between two
blocks (`from`, `to`), or at a use (LLVM 16+).

`ScalarEvolution` represents values as symbolic expressions: `se[v]` returns a `SCEV`,
with a concrete type per kind of expression (`SCEVAddRecExpr`, `SCEVConstant`, ...) and
properties for its operands, value or loop. Expressions can be combined (`scev_add`,
`scev_minus`), searched (`contains_scev(s, SCEVAddRecExpr)`), and bounded
(`ConstantRange(se, s)`). `LoopInfo` returns the innermost `Loop` of a block (`li[bb]`).

`dominates(domtree, inst, use)` and `dominates(domtree, bb1, bb2)` check the dominance of
uses and blocks, and `is_trivially_dead` / `erase_trivially_dead!` find and (recursively)
erase unused instructions without side effects.


## LLVM.jl v10.0

LLVM.jl 10 uses a smaller set of consistent names and explicit ownership rules. The
highlights below describe the main changes for packages upgrading to this release.

### Generated IR and Julia interop

`@llvmgenerated` defines staged functions that generate LLVM IR from a Julia signature;
`generate_llvmcall` supports hand-written generators. These replace repeated LLVM and
Julia signature declarations in `create_function` / `call_function` code. Static arguments
remain available in the generator but are omitted from the `llvmcall` ABI. Generators
support explicit `Vararg{T,N}` syntax and compile once across
specializations, reducing the cost of generating IR for new argument types.

### Namespaces, properties and IR views

`using LLVM` exports only `@dispose`. Opt into `LLVM.IR`, `LLVM.Build`, `LLVM.Passes`, and
`LLVM.ORC`, or qualify names. The old getter and setter functions were removed without
deprecations; see the *Vocabularies* and *Properties* sections of the Essentials manual
for the new spellings.
Object state and relationships use properties: `f.name`,
`f.blocks`, `inst.parent`, `mod.globals`, and writable forms such as `gv.linkage = ...`.
Collections are live IR views; use `collect` or `copy(mod.used)` for a snapshot.
Use `LLVM.before(inst)` and `LLVM.at_end(bb)`
for insertion and movement; the other factories are `LLVM.after`, `LLVM.at_begin`, and
`LLVM.after_phis`. An instruction moved with
`move!(inst, builder.position)` keeps its own debug location; assign
`inst.debug_location = builder.debug_location` to copy the builder's location. Debug
records inserted at a head position reverse their order on LLVM 19 and later.

### Types, constants and attributes

LLVM types and constants are IR objects with explicit properties and element views.
Constructors return the actual LLVM constant kind, including canonical zero, undef and
poison aggregates. Multidimensional constant arrays handle zero extents. Named Julia
struct constants honor `packed=true` and reject incompatible reuse. Data layout sizes
have explicit units: `bit_size`, `storage_size`, and `abi_size`. `element_at` and `offsetof`
use one-based struct fields; GEP indices in IR remain zero-based. Attribute kind keys are
Symbols and string attributes remain Strings. Old integer-kind comparisons can silently
become false. `MemoryEffects` works across supported LLVM versions when representable.

### Atomics

Builders accept orderings, scopes, alignment and volatility together. Positional forms
and property setters apply the same ordering checks. Partword expansion requires a fixed,
naturally aligned value and rejects pointer-valued subword operations. Pointer-to-integer
atomic lowering requires an integral pointer representation. The expansion helpers retain
atomic initial loads, pointer provenance, metadata, volatility and alignment. Code that
requires a scope should name it explicitly; the default is system scope.

### Debug information

Debug types follow LLVM's local-scope hierarchy. Temporary nodes have owned handles, and
DIBuilder inputs accept metadata operand views after checking their elements. Parameter
numbers are positive and one-based. Debug-record insertion uses explicit positions; the
direction of debug-location assignment matters when porting old `debuglocation!` calls.

### ORC and ownership

Thread-safe modules, target machines, buffers and JIT resources distinguish owning,
borrowed and consumed wrappers. Call `LLVM.consume!(x)` once foreign code has taken
ownership of `x`. A borrowed module from a thread-safe module is valid only during its
callback unless `unsafe_module` is used. Keep the exact Julia `LLJIT` wrapper that owns
foreign JIT callbacks rooted until the native JIT is destroyed. `jit.datalayout_string`
returns the text; `DataLayout(jit)` creates a queryable layout object.

### Passes and native execution

`PassBuilder` is the single pass-manager interface. Custom `ModulePass` and `FunctionPass`
callbacks accept `required=true` when correctness requires LLVM to run them even where it
skips optional passes. Audit legacy correctness passes during migration. Target
emission reports deferred diagnostics. Legacy execution
engines gain explicit execution and static constructor/destructor runners. Machine code
can be decoded lazily with `Disassembler` and `disassemble`.

### Additional features

Stack allocation builders accept `align`; functions expose alignment. Global aliases and
ifuncs have wrappers and collection views. Integer poison flags, exact floating-point
constant bit patterns, debug-record inspection and memory-effect attributes are supported.
Common IR traversal and builder calls are faster.


## LLVM.jl v9.13

New features:

- Functions and global variables can be reordered with `move_before` and `move_after`, or
  sorted by name with `sort!`, enabling deterministic module layouts.
- Named metadata operands can be removed with `empty!`.


## LLVM.jl v9.12

New features:

- Support for LLVM 22, including `PtrToAddrInst` and the new `case_value`/`case_value!`
  accessors required now that switch case values are no longer regular operands.
- LLVM.jl can precompile without LLVMExtra, improving support for custom LLVM builds before
  their extensions library has been built.


## LLVM.jl v9.11

- Added [`convert_users_to_instructions!`](https://github.com/JuliaLLVM/LLVM.jl/pull/580)
  to materialize constant expressions and aggregates as instructions at their points of use.


## LLVM.jl v9.10

- Added the [`ExpandAtomicModifyPass`](https://github.com/JuliaLLVM/LLVM.jl/pull/564) used
  by Julia 1.13 and later.
- Improved compatibility with Julia's evolving module-decoration API, including direct use
  of `jl_decorate_llvm_module` on Julia 1.14.
- Thread-safe contexts now report LLVM diagnostics as Julia exceptions, and contexts are
  kept alive during exception unwinding to prevent invalid captured IR values.


## LLVM.jl v9.9

- Substantially expanded the [debug-info API](https://github.com/JuliaLLVM/LLVM.jl/pull/549),
  including builders and accessors for variables, expressions, locations, and records.


## LLVM.jl v9.8

- Added support for LLVM's newer attribute representation.
- Fixed LLJIT lookup on Windows by providing the frame-registration stubs expected by LLVM
  21.


## LLVM.jl v9.7

- Fixed and documented multi-output [`@asmcall`](https://github.com/JuliaLLVM/LLVM.jl/pull/552)
  for homogeneous tuple return types.
- Improved memory-checking accuracy for emitted buffers and contexts.


## LLVM.jl v9.6

- Added support for [lazy module parsing and linking](https://github.com/JuliaLLVM/LLVM.jl/pull/547).


## LLVM.jl v9.5

- Added support for LLVM 21.
- New pass-manager pipelines can use a [custom target transform
  implementation](https://github.com/JuliaLLVM/LLVM.jl/pull/542).
- `pointerref` and `pointerset` now reject non-power-of-two alignments instead of producing
  invalid IR that may be miscompiled.


## LLVM.jl v9.4

- Added support for LLVM 20.
- Added call-site and invocation attribute iterators, `local_unnamed_addr` accessors, and
  richer global-value metadata accessors.
- External libraries can register custom C++ passes, with exceptions propagated back to
  Julia instead of escaping through LLVM.
- Fixed global strings being emitted into the wrong address space.


## LLVM.jl v9.3

- New-pass-manager options are parsed by LLVM itself, improving support for version-specific
  pass parameters while retaining deprecations for renamed options.


## LLVM.jl v9.2

- Added support for LLVM 19.
- Extended the atomic-instruction API with ordering, synchronization-scope, and operation
  accessors.
- Fixed ownership tracking when transferring modules into `ThreadSafeModule`.


## LLVM.jl v9.1

The most important feature of this release is the addition of documentation, both in the
form of function docstrings, and an extensive manual.

As part of the documentation writing effort, many minor issues or areas for improvement were
identified, resulting in a large amount of minor, but breaking changes. For all of those,
deprecations are in place. However, it is strongly recommended to update your code to the
new APIs as soon as possible, which can be done by testing your code with `--depwarn=error`.

Technically beaking changes (unlikely to affect any users):

- Metadata values attached using the `metadata` function [now need to
  be](https://github.com/JuliaLLVM/LLVM.jl/pull/476) a subtype of `MDNode`. This behavior
  was already expected by LLVM, but only triggered a crash using an assertions build.
- Creating a `ThreadSafeModule` from a `Module` [now
  will](https://github.com/JuliaLLVM/LLVM.jl/pull/474) copy the source module into the active
  thread-safe context. This is a behavioural change, but is unlikely to affect any users.
  The previous behavior resulted in the wrong context being used, which could lead to
  crashes.

Minor changes (breaking changes with deprecations):

- Branch instruction predicate getters [have been
  renamed](https://github.com/JuliaLLVM/LLVM.jl/pull/473) from `predicate_int` and
  `predicate_float` to simply `predicate`. The old names are deprecated.
- Conversion of a `MDString` to a Julia string [is now
  implemented](https://github.com/JuliaLLVM/LLVM.jl/pull/470) using the `convert` method,
  rather than the `string` method. The old method is deprecated.
- The `delete!` and `unsafe_delete!` methods [have been
  renamed](https://github.com/JuliaLLVM/LLVM.jl/pull/467) to `remove!` and `erase!` to more
  closely match LLVM's terminology. The old names are deprecated.
- Copy constructors [have been deprecated](https://github.com/JuliaLLVM/LLVM.jl/pull/466) in
  favor of explicit `copy` methods.
- Several publicly unused APIs that had been deprecated upstream, have been removed:
  [`GlobalContext`](https://github.com/JuliaLLVM/LLVM.jl/pull/463),
  [`ModuleProvider`](https://github.com/JuliaLLVM/LLVM.jl/pull/465),
  [`PassRegistry`](https://github.com/JuliaLLVM/LLVM.jl/pull/461).

New features:

- A `lookup` function [has been added](https://github.com/JuliaLLVM/LLVM.jl/pull/458) to
  enable extracting the address of a compiled function from an execution engine. This makes
  it possible to simply `ccall` a compiled function without having to deal with
  `GenericValue`s.
- `globalstring!` and `globalstring_ptr!` now support `addrspace` and `add_null` arguments,
  similar to their C++ counterparts.


## LLVM.jl v9.0

Major changes:

- The `OperandBundle` API [was changed](https://github.com/JuliaLLVM/LLVM.jl/pull/437) to the
  upstream version, replacing `OperandBundleDef` and `OperandBundleUse` with
  `OperandBundle`, renaming `tag_name` to `tag` and removing `tag_id`. No deprecations are
  in place for this change.
- The `SyncScope` API [was changed](https://github.com/JuliaLLVM/LLVM.jl/pull/443) to the
  upstream version, switching from string-based synchronization scope names to a
  `SyncScope` object, while adding `is_atomic` check and `syncscope`/`syncscope!` getters
  and setters for atomic instructions. Deprecations are in place for the old API.

New features:

- Support for LLVM 18
- An alias-analysis pipeline [can now be
  specified](https://github.com/JuliaLLVM/LLVM.jl/pull/439) using the `NewPMAAManager` API.
- API wrappers [now come with](https://github.com/JuliaLLVM/LLVM.jl/pull/448) docstrings.
- Functions [have been added](https://github.com/JuliaLLVM/LLVM.jl/pull/447) to move between
  blocks, instructions and functions without having to iterate using the parent.


## LLVM.jl v8.1

Minor changes:

- Support for Julia versions below v1.10 has been dropped.

New features:

- A [memory checker](https://github.com/JuliaLLVM/LLVM.jl/pull/420) has been added. Toggling
  the `memcheck` preference to `true` will enable LLVM.jl to detect missing disposes, use
  after frees, etc.
- Support for `atomic_rmw!` with synchronizatin scopes [has been
  added](https://github.com/JuliaLLVM/LLVM.jl/pull/431)


## LLVM.jl v8.0

Major changes:

- The NewPM wrappers [have been overhauled](https://github.com/JuliaLLVM/LLVM.jl/pull/416) to
  be based on the upstream string-based interface, rather than maintaining various API
  extensions to expose the pass manager internals. There are no deprecations in place for
  this change.


## LLVM.jl v7.2

Minor changes:

- Metadata APIs [have been extended](https://github.com/JuliaLLVM/LLVM.jl/pull/414) to all
  value subtypes, making it possible to attach metadata to functions.


## LLVM.jl v7.1

Minor changes:

- The NewPM internalize pass [has been
  extended](https://github.com/JuliaLLVM/LLVM.jl/pull/409) to support a list of exported
  symbols. This makes it possible to switch GPUCompiler.jl to the new pass manager.


## LLVM.jl v7.0

Major changes:

- `LowerSIMDLoopPass` [was switched](https://github.com/JuliaLLVM/LLVM.jl/pull/398) to being a
  loop pass on Julia v1.10. This may require having to use a different pass manager.
