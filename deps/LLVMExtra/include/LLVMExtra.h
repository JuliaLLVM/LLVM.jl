#ifndef LLVMEXTRA_H
#define LLVMEXTRA_H

#include "llvm/Config/llvm-config.h"
#include <llvm-c/Core.h>
#include <llvm-c/Orc.h>
#include <llvm-c/Target.h>
#include <llvm-c/Transforms/PassBuilder.h>
#include <llvm-c/Types.h>
#ifdef __cplusplus
#include <llvm/Support/CBindingWrapping.h>
#endif

LLVM_C_EXTERN_C_BEGIN

// Initialization functions
LLVMBool LLVMExtraInitializeNativeTarget(void);
LLVMBool LLVMExtraInitializeNativeAsmParser(void);
LLVMBool LLVMExtraInitializeNativeAsmPrinter(void);
LLVMBool LLVMExtraInitializeNativeDisassembler(void);

// parse command-line options from an environment variable, like Julia does with
// `JULIA_LLVM_ARGS` (unlike LLVMParseCommandLineOptions, this exits on invalid options)
void LLVMExtraParseEnvironmentOptions(const char *ProgName, const char *EnvVar);

typedef enum {
  LLVMDebugEmissionKindNoDebug = 0,
  LLVMDebugEmissionKindFullDebug = 1,
  LLVMDebugEmissionKindLineTablesOnly = 2,
  LLVMDebugEmissionKindDebugDirectivesOnly = 3
} LLVMDebugEmissionKind;

// Missing functionality
void LLVMAppendToUsed(LLVMModuleRef Mod, LLVMValueRef *Values, size_t Count);
void LLVMAppendToCompilerUsed(LLVMModuleRef Mod, LLVMValueRef *Values, size_t Count);
size_t LLVMGetNumUsed(LLVMModuleRef Mod);
void LLVMGetUsed(LLVMModuleRef Mod, LLVMValueRef *Dest);
size_t LLVMGetNumCompilerUsed(LLVMModuleRef Mod);
void LLVMGetCompilerUsed(LLVMModuleRef Mod, LLVMValueRef *Dest);
void LLVMRemoveFromUsed(LLVMModuleRef Mod, LLVMValueRef *Values, size_t Count);
void LLVMRemoveFromCompilerUsed(LLVMModuleRef Mod, LLVMValueRef *Values, size_t Count);
void LLVMDumpMetadata(LLVMMetadataRef MD);
char *LLVMPrintMetadataToString(LLVMMetadataRef MD);
const char *LLVMDIScopeGetName(LLVMMetadataRef File, unsigned *Len);
void LLVMFunctionDeleteBody(LLVMValueRef Func);
void LLVMDestroyConstant(LLVMValueRef Const);
LLVMTypeRef LLVMGetFunctionType(LLVMValueRef Fn);
LLVMTypeRef LLVMGetGlobalValueType(LLVMValueRef Fn);

// Move a function or global variable to the position before `Before` (NULL for the end) in
// the given module's list, or insert it there if it isn't part of a module. Moving a value
// before itself is a no-op.
void LLVMExtraMoveFunction(LLVMValueRef Fn, LLVMModuleRef Mod, LLVMValueRef Before);
void LLVMExtraMoveGlobal(LLVMValueRef GlobalVar, LLVMModuleRef Mod, LLVMValueRef Before);
// the global value of a module with the given name, of any kind, or NULL
// (`Module::getNamedValue`)
LLVMValueRef LLVMExtraGetNamedValue(LLVMModuleRef M, const char *Name, size_t NameLen);

// Determine whether the given function type is a valid signature of the intrinsic with the
// given ID, and if so, get the overload types of the intrinsic for that signature (none for
// an intrinsic that is not overloaded). Returns true if the signature is valid, storing the
// number of overload types in *OverloadCount, and the types themselves in OverloadTypes if
// it is not NULL. Mirrors LLVMIntrinsicGetOverloadTypes (llvm/llvm-project#230425).
LLVMBool LLVMExtraIntrinsicGetOverloadTypes(unsigned ID, LLVMTypeRef FunctionTy,
                                            LLVMTypeRef *OverloadTypes,
                                            size_t *OverloadCount);

// Replace constant-expression/aggregate users of the given constants with
// equivalent instructions at each point of use; phi operands are materialized
// in their incoming block. Mirrors llvm::convertUsersOfConstantsToInstructions
// (llvm/IR/ReplaceConstant.h). Returns true if anything changed.
//
// The full four-parameter semantics are only available on LLVM 19+. On LLVM
// 17/18 only the single-argument overload exists, so RestrictToFunc,
// RemoveDeadConstants and IncludeSelf are fixed at nullptr/true/false
// respectively (the Julia wrapper rejects other values there). LLVM < 17 does
// not export the utility at all, so the function is unavailable.
#if LLVM_VERSION_MAJOR >= 17
LLVMBool LLVMConvertUsersOfConstantsToInstructions(LLVMValueRef *Consts,
                                                   size_t Count,
                                                   LLVMValueRef RestrictToFunc,
                                                   LLVMBool RemoveDeadConstants,
                                                   LLVMBool IncludeSelf);
#endif

// Attribute type detection (ConstantRange/ConstantRangeList kinds not exposed in C API)
#if LLVM_VERSION_MAJOR >= 19
LLVMBool LLVMIsConstantRangeAttribute(LLVMAttributeRef A);
#endif
#if LLVM_VERSION_MAJOR >= 20
LLVMBool LLVMIsConstantRangeListAttribute(LLVMAttributeRef A);
#endif

// command-line options
#if LLVM_VERSION_MAJOR < 24 // llvm/llvm-project#238461
// like LLVMParseCommandLineOptions, but returns non-zero and sets ErrorMessage (to be
// disposed of with LLVMDisposeMessage) if the options cannot be parsed
LLVMBool LLVMParseCommandLineOptionsWithError(int argc, const char *const *argv,
                                              const char *Overview, char **ErrorMessage);
#endif

// version information
#if LLVM_VERSION_MAJOR < 16 // D139381
void LLVMGetVersion(unsigned *Major, unsigned *Minor, unsigned *Patch);
#endif

// Bug fixes
#if LLVM_VERSION_MAJOR < 20 // llvm/llvm-project#105521
void LLVMSetInitializer2(LLVMValueRef GlobalVar, LLVMValueRef ConstantVal);
void LLVMSetPersonalityFn2(LLVMValueRef Fn, LLVMValueRef PersonalityFn);
#endif

// APIs without MetadataAsValue
const char *LLVMGetMDString2(LLVMMetadataRef MD, unsigned *Length);
unsigned LLVMGetMDNodeNumOperands2(LLVMMetadataRef MD);
void LLVMGetMDNodeOperands2(LLVMMetadataRef MD, LLVMMetadataRef *Dest);
LLVMMetadataRef LLVMGetMDNodeOperand2(LLVMMetadataRef MD, unsigned I);
unsigned LLVMGetNamedMetadataNumOperands2(LLVMNamedMDNodeRef NMD);
void LLVMGetNamedMetadataOperands2(LLVMNamedMDNodeRef NMD, LLVMMetadataRef *Dest);
LLVMMetadataRef LLVMGetNamedMetadataOperand2(LLVMNamedMDNodeRef NMD, unsigned I);
void LLVMAddNamedMetadataOperand2(LLVMNamedMDNodeRef NMD, LLVMMetadataRef Val);
void LLVMClearNamedMetadataOperands(LLVMNamedMDNodeRef NMD);
void LLVMSetNamedMetadataOperand2(LLVMNamedMDNodeRef NMD, unsigned I, LLVMMetadataRef Val);
void LLVMExtraEraseNamedMetadata(LLVMNamedMDNodeRef NMD);
void LLVMReplaceMDNodeOperandWith2(LLVMMetadataRef MD, unsigned I, LLVMMetadataRef New);
LLVMMetadataRef LLVMGetMetadata2(LLVMValueRef Inst, unsigned KindID);
void LLVMSetMetadata2(LLVMValueRef Inst, unsigned KindID, LLVMMetadataRef Node);
// a new distinct tuple node, whose operands may be NULL (`MDTuple::getDistinct`)
LLVMMetadataRef LLVMExtraMDTupleGetDistinct(LLVMContextRef C, LLVMMetadataRef *MDs,
                                            size_t Count);

// ORC API extensions
typedef struct LLVMOrcOpaqueIRCompileLayer *LLVMOrcIRCompileLayerRef;
void LLVMOrcIRCompileLayerEmit(LLVMOrcIRCompileLayerRef IRLayer,
                               LLVMOrcMaterializationResponsibilityRef MR,
                               LLVMOrcThreadSafeModuleRef TSM);
char *LLVMDumpJitDylibToString(LLVMOrcJITDylibRef JD);
// the module of a thread-safe module, without locking its context
LLVMModuleRef LLVMExtraThreadSafeModuleGetModuleUnlocked(LLVMOrcThreadSafeModuleRef TSM);
#if LLVM_VERSION_MAJOR >= 16
// move the module out of a thread-safe module (locking its context), leaving it empty
LLVMModuleRef LLVMExtraThreadSafeModuleTakeModule(LLVMOrcThreadSafeModuleRef TSM);
#endif

// The link order of a JITDylib: the JITDylibs in which ORC resolves the symbols that the
// code in the JITDylib refers to. Both JITDylibs must belong to the same execution session.
LLVMErrorRef LLVMExtraJITDylibSetLinkOrder(LLVMOrcJITDylibRef JD,
                                           LLVMOrcCJITDylibSearchOrder Order, size_t OrderSize,
                                           LLVMBool LinkAgainstThisJITDylibFirst);
LLVMErrorRef LLVMExtraJITDylibAddToLinkOrder(LLVMOrcJITDylibRef JD, LLVMOrcJITDylibRef Other,
                                             LLVMOrcJITDylibLookupFlags JDLookupFlags);
void LLVMExtraJITDylibRemoveFromLinkOrder(LLVMOrcJITDylibRef JD, LLVMOrcJITDylibRef Other);

// Configuration of layers created by LLVMOrcCreateRTDyldObjectLinkingLayer*.
// The object layer must be an RTDyldObjectLinkingLayer.
void LLVMOrcRTDyldObjectLinkingLayerSetOverrideObjectFlagsWithResponsibilityFlags(
    LLVMOrcObjectLayerRef RTDyldObjLinkingLayer, LLVMBool OverrideObjectFlags);
void LLVMOrcRTDyldObjectLinkingLayerSetAutoClaimResponsibilityForObjectSymbols(
    LLVMOrcObjectLayerRef RTDyldObjLinkingLayer, LLVMBool AutoClaimObjectSymbols);
// Apply the settings LLJIT uses for its default object layer on the given target triple.
void LLVMOrcRTDyldObjectLinkingLayerApplyTargetDefaults(
    LLVMOrcObjectLayerRef RTDyldObjLinkingLayer, const char *Triple);
// Dispose of a layer that was not handed over to a JIT, like LLVMOrcDisposeObjectLayer, but
// deregistering it from its execution session first, which RTDyldObjectLinkingLayer's
// destructor doesn't do.
void LLVMExtraDisposeRTDyldObjectLinkingLayer(LLVMOrcObjectLayerRef RTDyldObjLinkingLayer);

// Cloning functionality
typedef enum {
  LLVMCloneFunctionChangeTypeLocalChangesOnly = 0,
  LLVMCloneFunctionChangeTypeGlobalChanges = 1,
  LLVMCloneFunctionChangeTypeDifferentModule = 2,
  LLVMCloneFunctionChangeTypeClonedModule = 3
} LLVMCloneFunctionChangeType;

// A map from values and metadata to their replacements, like ValueToValueMapTy, which is
// used and extended by the value mapper and when cloning functions. Entries follow their key
// when it is replaced (RAUW), and are removed when it is deleted.
typedef struct LLVMOpaqueValueMap *LLVMValueMapRef;
LLVMValueMapRef LLVMExtraCreateValueMap(void);
void LLVMExtraDisposeValueMap(LLVMValueMapRef VM);
// the entries whose value is not null (values are tracked, and become null when deleted)
size_t LLVMExtraValueMapGetNumEntries(LLVMValueMapRef VM);
void LLVMExtraValueMapGetEntries(LLVMValueMapRef VM, LLVMValueRef *Keys,
                                 LLVMValueRef *Values);
// NULL if Key is not mapped
LLVMValueRef LLVMExtraValueMapLookup(LLVMValueMapRef VM, LLVMValueRef Key);
void LLVMExtraValueMapSet(LLVMValueMapRef VM, LLVMValueRef Key, LLVMValueRef Val);
LLVMBool LLVMExtraValueMapErase(LLVMValueMapRef VM, LLVMValueRef Key);
void LLVMExtraValueMapClear(LLVMValueMapRef VM);
// the metadata part of the map
size_t LLVMExtraValueMapGetNumMetadataEntries(LLVMValueMapRef VM);
void LLVMExtraValueMapGetMetadataEntries(LLVMValueMapRef VM, LLVMMetadataRef *Keys,
                                         LLVMMetadataRef *Values);
LLVMMetadataRef LLVMExtraValueMapLookupMetadata(LLVMValueMapRef VM, LLVMMetadataRef Key);
void LLVMExtraValueMapSetMetadata(LLVMValueMapRef VM, LLVMMetadataRef Key,
                                  LLVMMetadataRef Val);
LLVMBool LLVMExtraValueMapEraseMetadata(LLVMValueMapRef VM, LLVMMetadataRef Key);

// Flags for the value mapper (RemapFlags), to be combined with a bitwise or.
typedef enum {
  LLVMRemapFlagsNone = 0,
  LLVMRemapFlagsNoModuleLevelChanges = 1,
  LLVMRemapFlagsIgnoreMissingLocals = 2,
  LLVMRemapFlagsReuseAndMutateDistinctMDs = 4,
  LLVMRemapFlagsNullMapMissingGlobalValues = 8
} LLVMRemapFlags;

// Map a value or metadata using a value map, which is extended with the mappings that are
// made, like MapValue and MapMetadata. The type mapper and the materializer are optional
// callbacks: the type mapper returns the type to use for a type, and the materializer a
// value to map a value to, or NULL to have the value mapper map it. The result is NULL if
// the value cannot be mapped (depending on the flags).
LLVMValueRef LLVMExtraMapValue(LLVMValueRef V, LLVMValueMapRef VM, unsigned Flags,
                               LLVMTypeRef (*TypeMapper)(LLVMTypeRef, void *),
                               void *TypeMapperData,
                               LLVMValueRef (*Materializer)(LLVMValueRef, void *),
                               void *MaterializerData);
LLVMMetadataRef LLVMExtraMapMetadata(LLVMMetadataRef MD, LLVMValueMapRef VM, unsigned Flags,
                                     LLVMTypeRef (*TypeMapper)(LLVMTypeRef, void *),
                                     void *TypeMapperData,
                                     LLVMValueRef (*Materializer)(LLVMValueRef, void *),
                                     void *MaterializerData);

// Clone the body of OldFunc into NewFunc, like CloneFunctionInto, using and extending the
// value map VM (which must map the arguments of OldFunc).
void LLVMExtraCloneFunctionInto(LLVMValueRef NewFunc, LLVMValueRef OldFunc,
                                LLVMValueMapRef VM, LLVMCloneFunctionChangeType Changes,
                                const char *NameSuffix,
                                LLVMTypeRef (*TypeMapper)(LLVMTypeRef, void *),
                                void *TypeMapperData,
                                LLVMValueRef (*Materializer)(LLVMValueRef, void *),
                                void *MaterializerData);

// Copy the attributes of OldFunc to NewFunc, like CloneFunctionAttributesInto: the function
// and return attributes, the parameter attributes of the arguments that VM maps to arguments
// of NewFunc, and the other properties of the function (like its calling convention and
// GC), with the personality function and prefix and prologue data mapped.
void LLVMExtraCloneFunctionAttributesInto(LLVMValueRef NewFunc, LLVMValueRef OldFunc,
                                          LLVMValueMapRef VM, LLVMBool ModuleLevelChanges,
                                          LLVMTypeRef (*TypeMapper)(LLVMTypeRef, void *),
                                          void *TypeMapperData,
                                          LLVMValueRef (*Materializer)(LLVMValueRef, void *),
                                          void *MaterializerData);

// Remap the instructions of F in place, and the debug records attached to them, like a
// ValueMapper's remapInstruction and remapDbgRecordRange. Metadata whose kind (an
// LLVMMetadataKind) is IdentityMDKind is mapped to itself, like with an IdentityMD predicate;
// pass UINT_MAX for none.
void LLVMExtraRemapInstructions(LLVMValueRef F, LLVMValueMapRef VM, unsigned Flags,
                                unsigned IdentityMDKind,
                                LLVMTypeRef (*TypeMapper)(LLVMTypeRef, void *),
                                void *TypeMapperData,
                                LLVMValueRef (*Materializer)(LLVMValueRef, void *),
                                void *MaterializerData);

// Prepare mapping a value or metadata, cloning a function or its attributes, or remapping
// instructions, with a value map and type mapper: call the type mapper on every type that
// the operation will map (so that a type mapper that fails can do so before anything is
// mapped), and remove the entries for deleted values that the operation would look up (the
// value mapper expects every entry to have a value). The type mapper may be NULL.
void LLVMExtraPrepareMapValue(LLVMValueRef V, LLVMValueMapRef VM,
                              LLVMTypeRef (*TypeMapper)(LLVMTypeRef, void *),
                              void *TypeMapperData);
void LLVMExtraPrepareMapMetadata(LLVMMetadataRef MD, LLVMValueMapRef VM,
                                 LLVMTypeRef (*TypeMapper)(LLVMTypeRef, void *),
                                 void *TypeMapperData);
void LLVMExtraPrepareCloneFunctionInto(LLVMValueRef OldFunc, LLVMValueMapRef VM,
                                       LLVMCloneFunctionChangeType Changes,
                                       LLVMTypeRef (*TypeMapper)(LLVMTypeRef, void *),
                                       void *TypeMapperData);
void LLVMExtraPrepareCloneFunctionAttributesInto(LLVMValueRef OldFunc, LLVMValueMapRef VM,
                                                 LLVMTypeRef (*TypeMapper)(LLVMTypeRef, void *),
                                                 void *TypeMapperData);
void LLVMExtraPrepareRemapInstructions(LLVMValueRef F, LLVMValueMapRef VM, unsigned Flags,
                                       unsigned IdentityMDKind,
                                       LLVMTypeRef (*TypeMapper)(LLVMTypeRef, void *),
                                       void *TypeMapperData);

LLVMBasicBlockRef LLVMCloneBasicBlock(LLVMBasicBlockRef BB, const char *NameSuffix,
                                      LLVMValueRef *ValueMap, unsigned ValueMapElements,
                                      LLVMValueRef F);

// Operand bundles
#if LLVM_VERSION_MAJOR < 18 // llvm-project/llvm#73914
typedef struct LLVMOpaqueOperandBundle *LLVMOperandBundleRef;
LLVMOperandBundleRef LLVMCreateOperandBundle(const char *Tag, size_t TagLen,
                                             LLVMValueRef *Args,
                                             unsigned NumArgs);
void LLVMDisposeOperandBundle(LLVMOperandBundleRef Bundle);
const char *LLVMGetOperandBundleTag(LLVMOperandBundleRef Bundle, size_t *Len);
unsigned LLVMGetNumOperandBundleArgs(LLVMOperandBundleRef Bundle);
LLVMValueRef LLVMGetOperandBundleArgAtIndex(LLVMOperandBundleRef Bundle,
                                            unsigned Index);
unsigned LLVMGetNumOperandBundles(LLVMValueRef C);
LLVMOperandBundleRef LLVMGetOperandBundleAtIndex(LLVMValueRef C,
                                                 unsigned Index);
LLVMValueRef LLVMBuildInvokeWithOperandBundles(
    LLVMBuilderRef, LLVMTypeRef Ty, LLVMValueRef Fn, LLVMValueRef *Args,
    unsigned NumArgs, LLVMBasicBlockRef Then, LLVMBasicBlockRef Catch,
    LLVMOperandBundleRef *Bundles, unsigned NumBundles, const char *Name);
LLVMValueRef
LLVMBuildCallWithOperandBundles(LLVMBuilderRef, LLVMTypeRef, LLVMValueRef Fn,
                                LLVMValueRef *Args, unsigned NumArgs,
                                LLVMOperandBundleRef *Bundles,
                                unsigned NumBundles, const char *Name);
#endif
// a copy of a call, invoke or callbr instruction with the given operand bundles instead of
// its own, which isn't inserted into a basic block (like CallBase::Create(CB, Bundles))
LLVMValueRef LLVMExtraCallBaseWithOperandBundles(LLVMValueRef Call,
                                                 LLVMOperandBundleRef *Bundles,
                                                 unsigned NumBundles);
// replace the attribute list of a call, invoke or callbr instruction by the one of a
// function or another call (`CallBase::setAttributes(Src->getAttributes())`)
void LLVMExtraCopyAttributeList(LLVMValueRef Dst, LLVMValueRef Src);

// Metadata API extensions
LLVMValueRef LLVMMetadataAsValue2(LLVMContextRef C, LLVMMetadataRef Metadata);
void LLVMReplaceAllMetadataUsesWith(LLVMValueRef Old, LLVMValueRef New);
#if LLVM_VERSION_MAJOR < 17 // D136637
void LLVMReplaceMDNodeOperandWith(LLVMValueRef V, unsigned Index,
                                  LLVMMetadataRef Replacement);
#endif

// Constant data
#if LLVM_VERSION_MAJOR < 21
LLVMValueRef LLVMConstDataArray(LLVMTypeRef ElementTy, const void *Data,
                                size_t SizeInBytes);
#endif

// Missing opaque pointer APIs
#if LLVM_VERSION_MAJOR < 17
LLVMBool LLVMContextSupportsTypedPointers(LLVMContextRef C);
#endif

// Target extension type accessors
#if LLVM_VERSION_MAJOR >= 16 && LLVM_VERSION_MAJOR < 19 // llvm/llvm-project#96447
const char *LLVMGetTargetExtTypeName(LLVMTypeRef TargetExtTy);
unsigned LLVMGetTargetExtTypeNumTypeParams(LLVMTypeRef TargetExtTy);
LLVMTypeRef LLVMGetTargetExtTypeTypeParam(LLVMTypeRef TargetExtTy, unsigned Idx);
unsigned LLVMGetTargetExtTypeNumIntParams(LLVMTypeRef TargetExtTy);
unsigned LLVMGetTargetExtTypeIntParam(LLVMTypeRef TargetExtTy, unsigned Idx);
#endif

// Whether the size of a type depends on vscale, like Type::isScalableTy
LLVMBool LLVMExtraTypeIsScalable(LLVMTypeRef Ty);

// (Post)DominatorTree
typedef struct LLVMOpaqueDominatorTree *LLVMDominatorTreeRef;
LLVMDominatorTreeRef LLVMCreateDominatorTree(LLVMValueRef Fn);
void LLVMDisposeDominatorTree(LLVMDominatorTreeRef Tree);
LLVMBool LLVMDominatorTreeInstructionDominates(LLVMDominatorTreeRef Tree,
                                               LLVMValueRef InstA, LLVMValueRef InstB);
typedef struct LLVMOpaquePostDominatorTree *LLVMPostDominatorTreeRef;
LLVMPostDominatorTreeRef LLVMCreatePostDominatorTree(LLVMValueRef Fn);
void LLVMDisposePostDominatorTree(LLVMPostDominatorTreeRef Tree);
LLVMBool LLVMPostDominatorTreeInstructionDominates(LLVMPostDominatorTreeRef Tree,
                                                   LLVMValueRef InstA, LLVMValueRef InstB);

// fastmath
#if LLVM_VERSION_MAJOR < 18 // llvm/llvm-project#75123
enum {
  LLVMFastMathAllowReassoc = (1 << 0),
  LLVMFastMathNoNaNs = (1 << 1),
  LLVMFastMathNoInfs = (1 << 2),
  LLVMFastMathNoSignedZeros = (1 << 3),
  LLVMFastMathAllowReciprocal = (1 << 4),
  LLVMFastMathAllowContract = (1 << 5),
  LLVMFastMathApproxFunc = (1 << 6),
  LLVMFastMathNone = 0,
  LLVMFastMathAll = LLVMFastMathAllowReassoc | LLVMFastMathNoNaNs | LLVMFastMathNoInfs |
                    LLVMFastMathNoSignedZeros | LLVMFastMathAllowReciprocal |
                    LLVMFastMathAllowContract | LLVMFastMathApproxFunc,
};
typedef unsigned LLVMFastMathFlags;
LLVMFastMathFlags LLVMGetFastMathFlags(LLVMValueRef FPMathInst);
void LLVMSetFastMathFlags(LLVMValueRef FPMathInst, LLVMFastMathFlags FMF);
LLVMBool LLVMCanValueUseFastMathFlags(LLVMValueRef Inst);
#endif
// replace the fast-math flags of an instruction (`LLVMSetFastMathFlags` only adds flags)
void LLVMExtraSetFastMathFlags(LLVMValueRef FPMathInst, LLVMFastMathFlags FMF);

// tail call kinds
#if LLVM_VERSION_MAJOR < 18 // D153107
typedef enum {
  LLVMTailCallKindNone = 0,
  LLVMTailCallKindTail = 1,
  LLVMTailCallKindMustTail = 2,
  LLVMTailCallKindNoTail = 3,
} LLVMTailCallKind;
LLVMTailCallKind LLVMGetTailCallKind(LLVMValueRef CallInst);
void LLVMSetTailCallKind(LLVMValueRef CallInst, LLVMTailCallKind kind);
#endif

// atomics with syncscope
#if LLVM_VERSION_MAJOR < 20 // llvm/llvm-project#104775
unsigned LLVMGetSyncScopeID(LLVMContextRef C, const char *Name, size_t SLen);
LLVMValueRef LLVMBuildFenceSyncScope(LLVMBuilderRef B, LLVMAtomicOrdering ordering,
                                     unsigned SSID, const char *Name);
LLVMValueRef LLVMBuildAtomicRMWSyncScope(LLVMBuilderRef B, LLVMAtomicRMWBinOp op,
                                         LLVMValueRef PTR, LLVMValueRef Val,
                                         LLVMAtomicOrdering ordering, unsigned SSID);
LLVMValueRef LLVMBuildAtomicCmpXchgSyncScope(LLVMBuilderRef B, LLVMValueRef Ptr,
                                             LLVMValueRef Cmp, LLVMValueRef New,
                                             LLVMAtomicOrdering SuccessOrdering,
                                             LLVMAtomicOrdering FailureOrdering,
                                             unsigned SSID);
LLVMBool LLVMIsAtomic(LLVMValueRef Inst);
unsigned LLVMGetAtomicSyncScopeID(LLVMValueRef AtomicInst);
void LLVMSetAtomicSyncScopeID(LLVMValueRef AtomicInst, unsigned SSID);
#endif

// atomicrmw operations that LLVM supports before the C API does. These functions take and
// return the LLVMAtomicRMWBinOp values of LLVM 19 as integers, as they are out of range of
// the enum of the C API they are used with.
#if LLVM_VERSION_MAJOR >= 16 && LLVM_VERSION_MAJOR < 19
LLVMValueRef LLVMExtraBuildAtomicRMWSyncScope(LLVMBuilderRef B, unsigned op, LLVMValueRef PTR,
                                              LLVMValueRef Val, LLVMAtomicOrdering ordering,
                                              unsigned SSID);
unsigned LLVMExtraGetAtomicRMWBinOp(LLVMValueRef AtomicRMWInst);
void LLVMExtraSetAtomicRMWBinOp(LLVMValueRef AtomicRMWInst, unsigned op);
#endif

// orderings of fences and atomicrmw instructions
#if LLVM_VERSION_MAJOR < 18 // llvm/llvm-project#65228
LLVMAtomicOrdering LLVMExtraGetOrdering(LLVMValueRef MemAccessInst);
void LLVMExtraSetOrdering(LLVMValueRef MemAccessInst, LLVMAtomicOrdering Ordering);
#endif

// more LLVMContextRef APIs
#if LLVM_VERSION_MAJOR < 20 // llvm/llvm-project#99087
LLVMContextRef LLVMGetValueContext(LLVMValueRef Val);
LLVMContextRef LLVMGetBuilderContext(LLVMBuilderRef Builder);
#endif

// build an `llvm.assume` call with an `align` operand bundle, which assumes that a pointer
// is aligned (`IRBuilder::CreateAlignmentAssumption`, with the data layout of the module of
// the insertion block)
LLVMValueRef LLVMExtraBuildAlignmentAssumption(LLVMBuilderRef B, LLVMValueRef Ptr,
                                               uint64_t Align);

// expansion of atomics, using LLVM's own utilities or copies of AtomicExpandPass code. The
// operations take the LLVMAtomicRMWBinOp values of the most recent C API, as integers.
LLVMValueRef LLVMExtraBuildAtomicRMWValue(LLVMBuilderRef B, unsigned Op, LLVMValueRef Loaded,
                                          LLVMValueRef Val);
LLVMValueRef LLVMExtraBuildCmpXchgValue(LLVMBuilderRef B, LLVMValueRef PointerVal, LLVMValueRef Cmp,
                                        LLVMValueRef Val, unsigned Alignment,
                                        LLVMValueRef *Success);
// lower an atomic instruction to a load and store with the alignment and volatility of the
// instruction (copies of lowerAtomicRMWInst and lowerAtomicCmpXchgInst), or with LLVM's own
// functions (the Upstream variants), which don't preserve them
LLVMBool LLVMExtraLowerAtomicRMWInst(LLVMValueRef RMWI);
LLVMBool LLVMExtraLowerAtomicCmpXchgInst(LLVMValueRef CXI);
LLVMBool LLVMExtraLowerAtomicRMWInstUpstream(LLVMValueRef RMWI);
LLVMBool LLVMExtraLowerAtomicCmpXchgInstUpstream(LLVMValueRef CXI);
LLVMBool LLVMExtraExpandAtomicRMWToCmpXchg(LLVMValueRef RMWI);
LLVMValueRef LLVMExtraCastAtomicToInteger(LLVMValueRef Inst);
LLVMBool LLVMExtraIsNonIntegralPointerType(LLVMModuleRef M, LLVMTypeRef T);
LLVMBool LLVMExtraMustNotIntroducePtrToInt(LLVMModuleRef M, LLVMTypeRef T);
typedef struct {
  LLVMTypeRef WordType;
  LLVMTypeRef ValueType;
  LLVMTypeRef IntValueType;
  LLVMValueRef AlignedAddr;
  unsigned AlignedAddrAlignment;
  LLVMValueRef ShiftAmt;
  LLVMValueRef Mask;
  LLVMValueRef InvMask;
} LLVMExtraPartwordMaskValues;
void LLVMExtraCreatePartwordMaskValues(LLVMBuilderRef B, LLVMTypeRef ValueType,
                                       LLVMValueRef Addr, unsigned AddrAlign,
                                       unsigned MinWordSize, LLVMExtraPartwordMaskValues *PMV);
LLVMValueRef LLVMExtraExtractMaskedValue(LLVMBuilderRef B, LLVMValueRef WideWord,
                                         const LLVMExtraPartwordMaskValues *PMV);
LLVMValueRef LLVMExtraInsertMaskedValue(LLVMBuilderRef B, LLVMValueRef WideWord,
                                        LLVMValueRef Updated,
                                        const LLVMExtraPartwordMaskValues *PMV);
LLVMBool LLVMExtraExpandPartwordAtomicRMW(LLVMValueRef RMWI, unsigned MinWordSize);
LLVMBool LLVMExtraExpandPartwordCmpXchg(LLVMValueRef CXI, unsigned MinWordSize);

// the name of a synchronization scope, or NULL if the context does not know it
const char *LLVMExtraGetSyncScopeName(LLVMContextRef C, unsigned SSID, size_t *Len);

// optimization remarks: those of passes that performed an optimization, that missed one,
// or that describe an analysis
typedef enum {
  LLVMExtraRemarkPassed,
  LLVMExtraRemarkMissed,
  LLVMExtraRemarkAnalysis,
} LLVMExtraRemarkKind;
// the details of a diagnostic that is an optimization remark; returns false for other
// diagnostics. The strings are copies, to be disposed of with LLVMDisposeMessage, and the
// file is empty (and the line and column 0) if the remark has no debug location.
LLVMBool LLVMExtraGetRemarkInfo(LLVMDiagnosticInfoRef DI, LLVMExtraRemarkKind *Kind,
                                char **PassName, char **RemarkName, char **FunctionName,
                                char **Message, char **File, unsigned *Line,
                                unsigned *Column);
// the arguments of a diagnostic that is an optimization remark, which make up its message:
// the key of each (`String` for plain text) and its value as rendered by LLVM. The strings
// are copies, to be disposed of with LLVMDisposeMessage.
unsigned LLVMExtraGetRemarkNumArguments(LLVMDiagnosticInfoRef DI);
void LLVMExtraGetRemarkArgument(LLVMDiagnosticInfoRef DI, unsigned Index, char **Key,
                                char **Value);
// whether a pass emitting remarks of this kind should build them, i.e., whether the
// diagnostic handler of the context enables them for the pass (e.g., using -pass-remarks)
// or the context writes remarks of the pass to a file. This is what
// OptimizationRemarkEmitter checks before building a remark, but per kind and pass.
LLVMBool LLVMExtraIsRemarkEnabled(LLVMContextRef C, LLVMExtraRemarkKind Kind,
                                  const char *PassName);

// an optimization remark under construction: its message is made of arguments, either
// plain text or named values, which LLVM renders like the `ore::NV` arguments of its
// passes.
typedef struct LLVMOpaqueOptimizationRemark *LLVMOptimizationRemarkRef;
LLVMOptimizationRemarkRef LLVMExtraCreateOptimizationRemark(LLVMExtraRemarkKind Kind,
                                                            const char *PassName,
                                                            const char *RemarkName,
                                                            LLVMValueRef Inst);
void LLVMExtraDisposeOptimizationRemark(LLVMOptimizationRemarkRef R);
void LLVMExtraOptimizationRemarkAppendString(LLVMOptimizationRemarkRef R, const char *Str);
void LLVMExtraOptimizationRemarkAppendNamedString(LLVMOptimizationRemarkRef R,
                                                  const char *Key, const char *Str);
void LLVMExtraOptimizationRemarkAppendValue(LLVMOptimizationRemarkRef R, const char *Key,
                                            LLVMValueRef V);
void LLVMExtraOptimizationRemarkAppendType(LLVMOptimizationRemarkRef R, const char *Key,
                                           LLVMTypeRef T);
void LLVMExtraOptimizationRemarkAppendInt(LLVMOptimizationRemarkRef R, const char *Key,
                                          int64_t N);
void LLVMExtraOptimizationRemarkAppendUnsigned(LLVMOptimizationRemarkRef R,
                                               const char *Key, uint64_t N);
void LLVMExtraOptimizationRemarkAppendBool(LLVMOptimizationRemarkRef R, const char *Key,
                                           LLVMBool B);

// write the optimization remarks emitted in a context to a file, in a format LLVM supports
// (`yaml` or `bitstream`), optionally only those of passes matching a regular expression,
// like the -pass-remarks-output option of opt. Returns NULL and sets the error message on
// failure. Disposing of the handle finishes the file and stops writing remarks to it.
typedef struct LLVMOpaqueRemarkFile *LLVMRemarkFileRef;
LLVMRemarkFileRef LLVMExtraCreateRemarkFile(LLVMContextRef C, const char *Filename,
                                            const char *Passes, const char *Format,
                                            char **ErrorMessage);
void LLVMExtraDisposeRemarkFile(LLVMRemarkFileRef F);

// NewPM extensions
typedef struct LLVMOpaquePassBuilderExtensions *LLVMPassBuilderExtensionsRef;
LLVMPassBuilderExtensionsRef LLVMCreatePassBuilderExtensions(void);
void LLVMDisposePassBuilderExtensions(LLVMPassBuilderExtensionsRef Extensions);
void LLVMPassBuilderExtensionsPushRegistrationCallbacks(LLVMPassBuilderExtensionsRef Options,
                                                        void (*RegistrationCallback)(void *));
// mark the run of a pipeline as failed, e.g., because a custom pass threw an exception:
// the passes that remain to run are skipped, except for required ones (like the pass
// managers and adaptors, which skip the passes they contain); custom passes are skipped
// even if they are required
void LLVMExtraPassBuilderExtensionsAbort(LLVMPassBuilderExtensionsRef Extensions);
typedef LLVMBool (*LLVMJuliaModulePassCallback)(LLVMModuleRef M, void *Thunk);
typedef LLVMBool (*LLVMJuliaFunctionPassCallback)(LLVMValueRef F, void *Thunk);
// Callbacks must not allow exceptions implemented with setjmp/longjmp to
// escape. Doing so bypasses destructors in LLVM's C++ pass runner. Clients
// should catch exceptions in the callback and propagate failures out-of-band.
void LLVMPassBuilderExtensionsRegisterModulePass(LLVMPassBuilderExtensionsRef Options,
                                                 const char *PassName,
                                                 LLVMJuliaModulePassCallback Callback,
                                                 void *Thunk);
void LLVMPassBuilderExtensionsRegisterFunctionPass(LLVMPassBuilderExtensionsRef Options,
                                                   const char *PassName,
                                                   LLVMJuliaFunctionPassCallback Callback,
                                                   void *Thunk);
void LLVMPassBuilderExtensionsRegisterModulePassWithRequired(LLVMPassBuilderExtensionsRef Options,
                                                             const char *PassName,
                                                             LLVMJuliaModulePassCallback Callback,
                                                             void *Thunk, LLVMBool Required);
void LLVMPassBuilderExtensionsRegisterFunctionPassWithRequired(LLVMPassBuilderExtensionsRef Options,
                                                               const char *PassName,
                                                               LLVMJuliaFunctionPassCallback Callback,
                                                               void *Thunk, LLVMBool Required);

// Custom function passes that use analyses. The callback receives the function analysis
// manager of the pipeline, and an output object that it sets (with
// `LLVMExtraSetPreservedAnalyses`) to the analyses that remain valid after the pass; it
// starts out as preserving none. Analysis results obtained from the manager are owned by
// it, and must not be used after the callback returns.
typedef struct LLVMOpaqueFunctionAnalysisManager *LLVMFunctionAnalysisManagerRef;
typedef struct LLVMOpaquePreservedAnalyses *LLVMPreservedAnalysesRef;
typedef void (*LLVMJuliaFunctionPassWithAnalysesCallback)(LLVMValueRef F,
                                                         LLVMFunctionAnalysisManagerRef AM,
                                                         LLVMPreservedAnalysesRef PA,
                                                         void *Thunk);
void LLVMExtraPassBuilderExtensionsRegisterFunctionPassWithAnalyses(
    LLVMPassBuilderExtensionsRef Extensions, const char *PassName,
    LLVMJuliaFunctionPassWithAnalysesCallback Callback, void *Thunk, LLVMBool Required);
// the function analyses that can be queried, preserved and invalidated
typedef enum {
  LLVMExtraDominatorTreeAnalysis,
  LLVMExtraPostDominatorTreeAnalysis,
  LLVMExtraAssumptionAnalysis,
  LLVMExtraLazyValueAnalysis,
  LLVMExtraScalarEvolutionAnalysis,
  LLVMExtraLoopAnalysis,
  LLVMExtraMemorySSAAnalysis,
} LLVMExtraFunctionAnalysis;
// get the result of an analysis for a function, computing it if needed (the result type
// depends on the analysis, e.g. a `DominatorTree *`)
void *LLVMExtraFunctionAnalysisManagerGetResult(LLVMFunctionAnalysisManagerRef AM,
                                                LLVMValueRef F,
                                                LLVMExtraFunctionAnalysis Analysis);
// get the result of an analysis for a function if it has been computed, or NULL
void *LLVMExtraFunctionAnalysisManagerGetCachedResult(LLVMFunctionAnalysisManagerRef AM,
                                                      LLVMValueRef F,
                                                      LLVMExtraFunctionAnalysis Analysis);
// a set of preserved analyses is passed as: whether all analyses are preserved, whether
// all function analyses are preserved (because the pass invalidated the ones it did not
// preserve itself), whether all CFG analyses are preserved, and a list of individual
// analyses that are preserved
void LLVMExtraSetPreservedAnalyses(LLVMPreservedAnalysesRef PA, LLVMBool All,
                                   LLVMBool Functions, LLVMBool CFG,
                                   const LLVMExtraFunctionAnalysis *Analyses,
                                   unsigned NumAnalyses);
// query a set of preserved analyses, in the same terms
void LLVMExtraGetPreservedAnalyses(LLVMPreservedAnalysesRef PA, LLVMBool *All,
                                   LLVMBool *Functions, LLVMBool *CFG);
LLVMBool LLVMExtraPreservedAnalysesIsPreserved(LLVMPreservedAnalysesRef PA,
                                               LLVMExtraFunctionAnalysis Analysis);
void LLVMExtraDisposePreservedAnalyses(LLVMPreservedAnalysesRef PA);
// invalidate the analyses of a function that are not in the given set
void LLVMExtraFunctionAnalysisManagerInvalidate(LLVMFunctionAnalysisManagerRef AM,
                                                LLVMValueRef F, LLVMBool All,
                                                LLVMBool Functions, LLVMBool CFG,
                                                const LLVMExtraFunctionAnalysis *Analyses,
                                                unsigned NumAnalyses);
// forcibly remove all cached analysis results of a function, including those that survive
// invalidation, e.g., before the function is deleted
void LLVMExtraFunctionAnalysisManagerClear(LLVMFunctionAnalysisManagerRef AM, LLVMValueRef F);
// emit an optimization remark, and dispose of it. It is emitted through the
// OptimizationRemarkEmitter of its function that the analysis manager caches, or, if AM
// is NULL, through one that isn't cached, e.g., in a loop pass (which has no access to
// function analyses that the loop pass manager does not provide). Either way, it is
// passed to the diagnostic handler of the context, and written to its remark file if it
// has one.
void LLVMExtraEmitOptimizationRemark(LLVMOptimizationRemarkRef R,
                                     LLVMFunctionAnalysisManagerRef AM);

// Custom module passes that use analyses. The callback receives the module analysis manager
// of the pipeline, from which the function analysis manager can be obtained, and an output
// object that it sets (with `LLVMExtraSetModulePreservedAnalyses`) like for function passes.
typedef struct LLVMOpaqueModuleAnalysisManager *LLVMModuleAnalysisManagerRef;
typedef void (*LLVMJuliaModulePassWithAnalysesCallback)(LLVMModuleRef M,
                                                       LLVMModuleAnalysisManagerRef AM,
                                                       LLVMPreservedAnalysesRef PA,
                                                       void *Thunk);
void LLVMExtraPassBuilderExtensionsRegisterModulePassWithAnalyses(
    LLVMPassBuilderExtensionsRef Extensions, const char *PassName,
    LLVMJuliaModulePassWithAnalysesCallback Callback, void *Thunk, LLVMBool Required);
// the function analysis manager of a module, through the module analysis manager's proxy
LLVMFunctionAnalysisManagerRef
LLVMExtraModuleAnalysisManagerGetFunctionAnalysisManager(LLVMModuleAnalysisManagerRef AM,
                                                         LLVMModuleRef M);
// set the analyses preserved by a module pass: everything (`All`), nothing (if no other
// argument is set), or the given function analyses on every function of the module, where
// `Functions` preserves all function analyses (the pass invalidated the functions it
// changed itself)
void LLVMExtraSetModulePreservedAnalyses(LLVMPreservedAnalysesRef PA, LLVMBool All,
                                         LLVMBool Functions, LLVMBool CFG,
                                         const LLVMExtraFunctionAnalysis *Analyses,
                                         unsigned NumAnalyses);
// Custom passes that take parameters, which are written as `name<parameters>` in a
// pipeline (or just `name` for empty parameters). When parsing a pipeline, the parameters
// callback is called with the parameters of an occurrence of the pass and the thunk it was
// registered with, and returns the thunk that the pass callback is called with when that
// occurrence runs, or NULL if the parameters are invalid. It can be called more than once
// for an occurrence, as LLVM also parses pass names to recognize their kind. The pass
// callbacks are those of passes that use analyses.
typedef void *(*LLVMJuliaPassParametersCallback)(const char *Parameters, void *Thunk);
void LLVMExtraPassBuilderExtensionsRegisterParametrizedModulePass(
    LLVMPassBuilderExtensionsRef Extensions, const char *PassName,
    LLVMJuliaModulePassWithAnalysesCallback Callback,
    LLVMJuliaPassParametersCallback ParametersCallback, void *Thunk, LLVMBool Required);
void LLVMExtraPassBuilderExtensionsRegisterParametrizedFunctionPass(
    LLVMPassBuilderExtensionsRef Extensions, const char *PassName,
    LLVMJuliaFunctionPassWithAnalysesCallback Callback,
    LLVMJuliaPassParametersCallback ParametersCallback, void *Thunk, LLVMBool Required);
#if LLVM_VERSION_MAJOR < 20 // llvm/llvm-project#102482
void LLVMPassBuilderExtensionsSetAAPipeline(LLVMPassBuilderExtensionsRef Extensions,
                                            const char *AAPipeline);
#endif
LLVMErrorRef LLVMRunJuliaPasses(LLVMModuleRef M, const char *Passes,
                                LLVMTargetMachineRef TM, LLVMPassBuilderOptionsRef Options,
                                LLVMPassBuilderExtensionsRef Extensions);
LLVMErrorRef LLVMRunJuliaPassesOnFunction(LLVMValueRef F, const char *Passes,
                                          LLVMTargetMachineRef TM,
                                          LLVMPassBuilderOptionsRef Options,
                                          LLVMPassBuilderExtensionsRef Extensions);
// Run a function pipeline on a function from a custom function pass that runs on it, with
// the function analysis manager of the pass. The passes share the analyses of the enclosing
// pipeline, and are instrumented by it. Returns the analyses that the passes preserved, like
// a nested function pass manager, as an object to be disposed of with
// `LLVMExtraDisposePreservedAnalyses`, or NULL if the pipeline could not be parsed.
LLVMErrorRef LLVMExtraRunJuliaPassesWithAnalyses(LLVMValueRef F, const char *Passes,
                                                LLVMTargetMachineRef TM,
                                                LLVMPassBuilderOptionsRef Options,
                                                LLVMPassBuilderExtensionsRef Extensions,
                                                LLVMFunctionAnalysisManagerRef AM,
                                                LLVMPreservedAnalysesRef *PA);
// Parse a module pipeline like `LLVMRunJuliaPasses` does, and print it with the names and
// parameters that LLVM knows the passes by, like `opt -print-pipeline-passes`. The
// printed pipeline should be disposed of with `LLVMDisposeMessage`.
LLVMErrorRef LLVMExtraPrintJuliaPasses(const char *Passes, LLVMTargetMachineRef TM,
                                       LLVMPassBuilderOptionsRef Options,
                                       LLVMPassBuilderExtensionsRef Extensions,
                                       char **Pipeline);

// Custom TargetTransformInfo
//
// Pipelines that don't have a TargetMachine (e.g. out-of-tree backends invoked
// through a CLI) normally see the baseline `TargetTransformInfoImplBase`, which
// reports conservative defaults (e.g. no flat address space, no branch
// divergence). That disables TTI-sensitive passes like InferAddressSpaces and
// UniformityAnalysis.
//
// Create an options handle with `LLVMCreateTTIOptions`, populate it through
// the `LLVMTTIOptionsSet*` setters, and attach it with
// `LLVMPassBuilderExtensionsSetTTI`. Unset fields fall back to the
// `TargetTransformInfoImplBase` behavior. Each callback is paired with its
// own `UserData` pointer (LLVM C-API convention); the caller must keep any
// pointee alive for the duration of each `LLVMRunJuliaPasses` call.

// Callback signatures.

// Predicate over an (FromAS, ToAS) pair. Used by isNoopAddrSpaceCast,
// isValidAddrSpaceCast, addrspacesMayAlias.
typedef LLVMBool (*LLVMTTIASPairPredicateFn)(unsigned FromAS, unsigned ToAS,
                                             void *UserData);

// Predicate over a single AS. Used by
// canHaveNonUndefGlobalInitializerInAddressSpace.
typedef LLVMBool (*LLVMTTIASPredicateFn)(unsigned AS, void *UserData);

// Predicate over a single Value. Used by isSourceOfDivergence, isAlwaysUniform.
typedef LLVMBool (*LLVMTTIValuePredicateFn)(LLVMValueRef V, void *UserData);

// Returns the inferred AS for a Value, or ~0u if no inference is made.
typedef unsigned (*LLVMTTIGetAssumedAddressSpaceFn)(LLVMValueRef V,
                                                    void *UserData);

// Returns the inferred AS for a Value guarded by a predicate. Writes the
// predicate value to `*OutPredicate` (or leaves it null if none), and returns
// the AS (or ~0u if no inference is made).
typedef unsigned (*LLVMTTIGetPredicatedAddressSpaceFn)(
    LLVMValueRef V, LLVMValueRef *OutPredicate, void *UserData);

// Rewrites an intrinsic call `II` after its operand `OldV` has been replaced
// by `NewV` (in a different address space). Returns the rewritten Value, or
// null if no rewrite is needed.
typedef LLVMValueRef (*LLVMTTIRewriteIntrinsicFn)(LLVMValueRef II,
                                                  LLVMValueRef OldV,
                                                  LLVMValueRef NewV,
                                                  void *UserData);

// Reports which operand indices of an intrinsic call are flat-AS pointer
// operands. The callback writes up to `MaxCount` indices into `OutOps`, stores
// the number written in `*OutCount`, and returns true if any operands were
// reported. If the target needs to report more than `MaxCount` operands
// (currently 32), the excess is silently truncated.
typedef LLVMBool (*LLVMTTICollectFlatAddressOperandsFn)(
    unsigned IID, int *OutOps, unsigned MaxCount, unsigned *OutCount,
    void *UserData);

// Opaque options handle; allocate with LLVMCreateTTIOptions, free with
// LLVMDisposeTTIOptions.
typedef struct LLVMOpaqueTTIOptions *LLVMTTIOptionsRef;

LLVMTTIOptionsRef LLVMCreateTTIOptions(void);
void LLVMDisposeTTIOptions(LLVMTTIOptionsRef Options);

// Field setters. Unset fields fall back to TargetTransformInfoImplBase
// behavior. Each callback setter takes a `(Callback, UserData)` pair; the
// user data is threaded back to that callback on every invocation.
void LLVMTTIOptionsSetFlatAddressSpace(LLVMTTIOptionsRef Options, unsigned AS);
void LLVMTTIOptionsSetHasBranchDivergence(LLVMTTIOptionsRef Options,
                                          LLVMBool Value);
void LLVMTTIOptionsSetIsSingleThreaded(LLVMTTIOptionsRef Options,
                                       LLVMBool Value);
void LLVMTTIOptionsSetIsNoopAddrSpaceCast(LLVMTTIOptionsRef Options,
                                          LLVMTTIASPairPredicateFn Callback,
                                          void *UserData);
void LLVMTTIOptionsSetIsValidAddrSpaceCast(LLVMTTIOptionsRef Options,
                                           LLVMTTIASPairPredicateFn Callback,
                                           void *UserData);
void LLVMTTIOptionsSetAddrSpacesMayAlias(LLVMTTIOptionsRef Options,
                                         LLVMTTIASPairPredicateFn Callback,
                                         void *UserData);
void LLVMTTIOptionsSetCanHaveGlobalInitializerInAS(
    LLVMTTIOptionsRef Options, LLVMTTIASPredicateFn Callback, void *UserData);
void LLVMTTIOptionsSetIsSourceOfDivergence(LLVMTTIOptionsRef Options,
                                           LLVMTTIValuePredicateFn Callback,
                                           void *UserData);
void LLVMTTIOptionsSetIsAlwaysUniform(LLVMTTIOptionsRef Options,
                                      LLVMTTIValuePredicateFn Callback,
                                      void *UserData);
void LLVMTTIOptionsSetGetAssumedAddressSpace(
    LLVMTTIOptionsRef Options, LLVMTTIGetAssumedAddressSpaceFn Callback,
    void *UserData);
void LLVMTTIOptionsSetGetPredicatedAddressSpace(
    LLVMTTIOptionsRef Options, LLVMTTIGetPredicatedAddressSpaceFn Callback,
    void *UserData);
void LLVMTTIOptionsSetRewriteIntrinsicWithAS(LLVMTTIOptionsRef Options,
                                             LLVMTTIRewriteIntrinsicFn Callback,
                                             void *UserData);
void LLVMTTIOptionsSetCollectFlatAddressOperands(
    LLVMTTIOptionsRef Options, LLVMTTICollectFlatAddressOperandsFn Callback,
    void *UserData);

// Attach a custom TTI to the pass builder. Copies the options into internal
// state; the caller retains ownership of the handle. Pass `NULL` to revert
// to the default TTI.
void LLVMPassBuilderExtensionsSetTTI(LLVMPassBuilderExtensionsRef Extensions,
                                     LLVMTTIOptionsRef Options);

// More DataLayout queries
unsigned LLVMGlobalsAddressSpace(LLVMTargetDataRef TD);
unsigned LLVMExtraAllocaAddressSpace(LLVMTargetDataRef TD);
// whether integers of the given width (in bits) are native to the target
LLVMBool LLVMExtraIsLegalInteger(LLVMTargetDataRef TD, uint64_t Width);
// the alignment of a pointer value that is known from the IR (`Value::getPointerAlignment`)
uint64_t LLVMExtraGetPointerAlignment(LLVMValueRef Ptr, LLVMTargetDataRef TD);

// Linker flags (mirrors `llvm::Linker::Flags`).
typedef enum {
  LLVMLinkerNone = 0,
  LLVMLinkerOverrideFromSrc = (1 << 0),
  LLVMLinkerLinkOnlyNeeded = (1 << 1),
} LLVMLinkerFlags;

// Extended variant of `LLVMLinkModules2` that accepts a bitmask of
// `LLVMLinkerFlags`. Destroys `Src` on success or failure, matching
// `LLVMLinkModules2`. Returns true on error.
LLVMBool LLVMLinkModules3(LLVMModuleRef Dest, LLVMModuleRef Src, unsigned Flags);

#if LLVM_VERSION_MAJOR >= 21
LLVMContextRef LLVMOrcThreadSafeContextGetContext(LLVMOrcThreadSafeContextRef TSCtx);
#endif

// poison-generating flags
#if LLVM_VERSION_MAJOR < 17 // D89252
LLVMBool LLVMGetNUW(LLVMValueRef ArithInst);
void LLVMSetNUW(LLVMValueRef ArithInst, LLVMBool HasNUW);
LLVMBool LLVMGetNSW(LLVMValueRef ArithInst);
void LLVMSetNSW(LLVMValueRef ArithInst, LLVMBool HasNSW);
LLVMBool LLVMGetExact(LLVMValueRef DivOrShrInst);
void LLVMSetExact(LLVMValueRef DivOrShrInst, LLVMBool IsExact);
#endif
#if LLVM_VERSION_MAJOR == 20 // llvm/llvm-project#145247
LLVMBool LLVMGetICmpSameSign(LLVMValueRef Inst);
void LLVMSetICmpSameSign(LLVMValueRef Inst, LLVMBool SameSign);
#endif

// switch case values (which stopped being operands in LLVM 22)
#if LLVM_VERSION_MAJOR < 22 // llvm/llvm-project#166842
LLVMValueRef LLVMGetSwitchCaseValue(LLVMValueRef Switch, unsigned i);
void LLVMSetSwitchCaseValue(LLVMValueRef Switch, unsigned i, LLVMValueRef CaseValue);
#endif

// floating-point constants from and to their bit pattern, as ceil(bits/64) words with
// the least significant word first
#if LLVM_VERSION_MAJOR < 22 // llvm/llvm-project#164381
LLVMValueRef LLVMConstFPFromBits(LLVMTypeRef Ty, const uint64_t N[]);
#endif
void LLVMExtraConstFPGetBits(LLVMValueRef ConstantVal, uint64_t N[]);
// the words of an integer constant, which can be wider than 64 bits
void LLVMExtraConstIntGetWords(LLVMValueRef ConstantVal, uint64_t N[]);

// debug records
#if LLVM_VERSION_MAJOR >= 19
#if LLVM_VERSION_MAJOR < 22 // llvm/llvm-project#151101
// LLVMGetFirstDbgRecord crashes on instructions that never had debug records attached
LLVMDbgRecordRef LLVMGetFirstDbgRecord2(LLVMValueRef Inst);
#endif
#if LLVM_VERSION_MAJOR < 20 // llvm/llvm-project#107802
LLVMDbgRecordRef LLVMGetNextDbgRecord(LLVMDbgRecordRef DbgRecord);
#endif
#if LLVM_VERSION_MAJOR < 22 // llvm/llvm-project#166383
typedef enum {
  LLVMDbgRecordLabel,
  LLVMDbgRecordDeclare,
  LLVMDbgRecordValue,
  LLVMDbgRecordAssign,
} LLVMDbgRecordKind;
LLVMMetadataRef LLVMDbgRecordGetDebugLoc(LLVMDbgRecordRef Rec);
LLVMDbgRecordKind LLVMDbgRecordGetKind(LLVMDbgRecordRef Rec);
LLVMValueRef LLVMDbgVariableRecordGetValue(LLVMDbgRecordRef Rec, unsigned OpIdx);
LLVMMetadataRef LLVMDbgVariableRecordGetVariable(LLVMDbgRecordRef Rec);
LLVMMetadataRef LLVMDbgVariableRecordGetExpression(LLVMDbgRecordRef Rec);
#endif
// the number of location operands of a variable record (more than one with DIArgList)
unsigned LLVMExtraDbgVariableRecordGetNumValues(LLVMDbgRecordRef Rec);
#endif

// the name of an attribute kind, as used in textual IR, or NULL for an invalid kind
const char *LLVMExtraGetAttributeKindName(unsigned KindID, size_t *Len);

// the category of an attribute kind, which determines the attributes it can be used for
LLVMBool LLVMExtraIsEnumAttributeKind(unsigned KindID);
LLVMBool LLVMExtraIsIntAttributeKind(unsigned KindID);
LLVMBool LLVMExtraIsTypeAttributeKind(unsigned KindID);
#if LLVM_VERSION_MAJOR >= 19
LLVMBool LLVMExtraIsConstantRangeAttributeKind(unsigned KindID);
#endif

// extractvalue and insertvalue with a path of indices
LLVMValueRef LLVMExtraBuildExtractValue(LLVMBuilderRef B, LLVMValueRef AggVal,
                                        const unsigned *Idxs, unsigned NumIdxs,
                                        const char *Name);
LLVMValueRef LLVMExtraBuildInsertValue(LLVMBuilderRef B, LLVMValueRef AggVal,
                                       LLVMValueRef EltVal, const unsigned *Idxs,
                                       unsigned NumIdxs, const char *Name);
// a call to llvm.assume with the given condition
LLVMValueRef LLVMExtraBuildAssumption(LLVMBuilderRef B, LLVMValueRef Cond);

// a vector constant with all elements equal to `Elt`, for fixed and scalable vector types
LLVMValueRef LLVMExtraConstVectorSplat(LLVMTypeRef VecTy, LLVMValueRef Elt);

// an alloca in the given address space, of `ArraySize` elements (or one if NULL)
LLVMValueRef LLVMExtraBuildAlloca(LLVMBuilderRef B, LLVMTypeRef Ty, unsigned AddrSpace,
                                  LLVMValueRef ArraySize, const char *Name);

// the constant byte offset of a GEP instruction or constant expression, as a signed integer
// of the index size of its address space, written to `Words` (which must have room for
// that many bits). returns false if the offset isn't constant.
unsigned LLVMExtraGetIndexSizeInBits(LLVMTargetDataRef TD, unsigned AddrSpace);
LLVMBool LLVMExtraGEPAccumulateConstantOffset(LLVMValueRef GEP, LLVMTargetDataRef TD,
                                              uint64_t *Words);
// strip the constant offsets of a pointer (GEPs with constant indices, and casts that don't
// change the address), returning the base pointer, and writing the accumulated byte offset
// to `Words` like LLVMExtraGEPAccumulateConstantOffset.
LLVMValueRef LLVMExtraStripAndAccumulateConstantOffsets(LLVMValueRef V, LLVMTargetDataRef TD,
                                                        LLVMBool AllowNonInbounds,
                                                        uint64_t *Words);

// insertion points: a block, the instruction to insert before (NULL for the end of the
// block), and whether to insert before the debug records at that position (the head bit
// of the iterator, which is ignored before LLVM 19)
//
// move an instruction to an insertion point, or insert it there if it isn't part of a block
void LLVMExtraMoveInstruction(LLVMValueRef Inst, LLVMBasicBlockRef BB, LLVMValueRef Before,
                              LLVMBool Head);
// the same, but taking the debug records that are attached to the instruction along, like
// moveBeforePreserving (which is the same as moveBefore before LLVM 19)
void LLVMExtraMoveInstructionPreserving(LLVMValueRef Inst, LLVMBasicBlockRef BB,
                                        LLVMValueRef Before, LLVMBool Head);
// move a basic block before `Before` (NULL for the end) in the given function, which may
// differ from its current one, or insert it there if it isn't part of a function
void LLVMExtraMoveBasicBlock(LLVMBasicBlockRef BB, LLVMValueRef Fn, LLVMBasicBlockRef Before);
// delete a basic block, also if it isn't part of a function
void LLVMExtraDeleteBasicBlock(LLVMBasicBlockRef BB);
// whether a `blockaddress` constant refers to a basic block
LLVMBool LLVMExtraBasicBlockHasAddressTaken(LLVMBasicBlockRef BB);
// the `musttail` call that precedes the return of a block, or NULL
LLVMValueRef LLVMExtraGetTerminatingMustTailCall(LLVMBasicBlockRef BB);
// set and get the insertion point of an instruction builder; the getter returns NULL if the
// builder isn't positioned
void LLVMExtraPositionBuilder(LLVMBuilderRef Builder, LLVMBasicBlockRef BB,
                              LLVMValueRef Before, LLVMBool Head);
LLVMBasicBlockRef LLVMExtraGetInsertPoint(LLVMBuilderRef Builder, LLVMValueRef *Before,
                                          LLVMBool *Head);
// the first insertion point of a block after its PHI nodes and EH pads; returns false if
// there is none (e.g., in a block that is terminated by a catchswitch)
LLVMBool LLVMExtraGetFirstInsertionPt(LLVMBasicBlockRef BB, LLVMValueRef *Before,
                                      LLVMBool *Head);
// the insertion point right after the definition of an instruction, where its value can be
// used (after the PHI nodes of its block for a PHI node, or in the normal destination of an
// invoke), storing its block; returns false if there is none (e.g., for a callbr)
LLVMBool LLVMExtraGetInsertionPointAfterDef(LLVMValueRef Inst, LLVMBasicBlockRef *BB,
                                            LLVMValueRef *Before, LLVMBool *Head);
// debug info nodes; the linkage name is empty if the subprogram has none
LLVMDebugEmissionKind LLVMExtraDICompileUnitGetEmissionKind(LLVMMetadataRef CU);
const char *LLVMExtraDISubprogramGetLinkageName(LLVMMetadataRef Subprogram, size_t *Len);
#if LLVM_VERSION_MAJOR >= 19
// insert a debug record at an insertion point, which must not be the end of a terminated
// block; requires the new debug info format
LLVMDbgRecordRef LLVMExtraDIBuilderInsertDeclareRecordAt(
    LLVMDIBuilderRef Builder, LLVMValueRef Storage, LLVMMetadataRef VarInfo,
    LLVMMetadataRef Expr, LLVMMetadataRef DL, LLVMBasicBlockRef BB, LLVMValueRef Before,
    LLVMBool Head);
LLVMDbgRecordRef LLVMExtraDIBuilderInsertDbgValueRecordAt(
    LLVMDIBuilderRef Builder, LLVMValueRef Val, LLVMMetadataRef VarInfo,
    LLVMMetadataRef Expr, LLVMMetadataRef DL, LLVMBasicBlockRef BB, LLVMValueRef Before,
    LLVMBool Head);
#if LLVM_VERSION_MAJOR >= 20
LLVMDbgRecordRef LLVMExtraDIBuilderInsertLabelAt(LLVMDIBuilderRef Builder,
                                                 LLVMMetadataRef LabelInfo,
                                                 LLVMMetadataRef DL, LLVMBasicBlockRef BB,
                                                 LLVMValueRef Before, LLVMBool Head);
#endif
#endif

// instructions
LLVMBool LLVMExtraInstructionComesBefore(LLVMValueRef Inst, LLVMValueRef Other);
LLVMBool LLVMExtraMayReadFromMemory(LLVMValueRef Inst);
LLVMBool LLVMExtraMayWriteToMemory(LLVMValueRef Inst);
LLVMBool LLVMExtraMayHaveSideEffects(LLVMValueRef Inst);
LLVMBool LLVMExtraIsCommutative(LLVMValueRef Inst);
// drop the metadata of an instruction, except for its debug location and other debug
// metadata (`Instruction::dropUnknownNonDebugMetadata`), and the given kinds
void LLVMExtraDropUnknownNonDebugMetadata(LLVMValueRef Inst, const unsigned *KnownIDs,
                                          unsigned NumKnownIDs);
// copy the metadata of an instruction, or only that of the given kinds if there are any
// (`Instruction::copyMetadata`)
void LLVMExtraCopyMetadata(LLVMValueRef Dest, LLVMValueRef Src, const unsigned *KindIDs,
                           unsigned NumKindIDs);
#if LLVM_VERSION_MAJOR >= 19
LLVMBool LLVMExtraCanInstructionHaveMMRAs(LLVMValueRef Inst);
#endif
// a new instruction that computes the same value as a constant expression, with the same
// operands, like ConstantExpr::getAsInstruction. It is not part of a basic block.
LLVMValueRef LLVMExtraConstantExprGetAsInstruction(LLVMValueRef CE);
// new instructions that are not part of a basic block, like `SelectInst::Create`,
// `ExtractElementInst::Create`, `ExtractValueInst::Create` and `CastInst::Create` without
// an insertion point. These don't fold constant operands; they return NULL if the operands
// are invalid for the instruction, or belong to different contexts.
LLVMValueRef LLVMExtraCreateSelect(LLVMValueRef If, LLVMValueRef Then, LLVMValueRef Else,
                                   const char *Name);
LLVMValueRef LLVMExtraCreateExtractElement(LLVMValueRef VecVal, LLVMValueRef Index,
                                           const char *Name);
LLVMValueRef LLVMExtraCreateExtractValue(LLVMValueRef AggVal, const unsigned *Idxs,
                                         unsigned NumIdxs, const char *Name);
LLVMValueRef LLVMExtraCreateCast(LLVMOpcode Op, LLVMValueRef Val, LLVMTypeRef DestTy,
                                 const char *Name);

// values
void LLVMExtraTakeName(LLVMValueRef Val, LLVMValueRef From);
LLVMValueRef LLVMExtraStripPointerCasts(LLVMValueRef Val);
LLVMValueRef LLVMExtraStripPointerCastsAndAliases(LLVMValueRef Val);
LLVMValueRef LLVMExtraStripInBoundsOffsets(LLVMValueRef Val);
// whether a value is wrapped in metadata, e.g., referred to by debug info
LLVMBool LLVMExtraIsUsedByMetadata(LLVMValueRef Val);
// replace the operands of a user that are `From` by `To`, and the location operands of a debug
// intrinsic, returning whether there were any (`User::replaceUsesOfWith`)
LLVMBool LLVMExtraReplaceUsesOfWith(LLVMValueRef User, LLVMValueRef From, LLVMValueRef To);

// the (0-based) number of the operand of its user that a use is
unsigned LLVMExtraGetOperandNo(LLVMUseRef U);
// the (0-based) index of the operand bundle of a call site that a use is an input of, or -1
// if it isn't the input of a bundle
int LLVMExtraGetUseBundleIndex(LLVMUseRef U);

// change the function that a call site calls, and its function type
// (`CallBase::setCalledFunction`)
void LLVMExtraSetCalledFunction(LLVMValueRef Call, LLVMValueRef Fn);
// the memory effects of a call site, combining its attributes with those of the called
// function and its operand bundles (`CallBase::getMemoryEffects`), as encoded by
// `MemoryEffects::toIntValue`. On LLVM 15, they are derived from the attributes that the
// `memory` attribute replaced, in the encoding of LLVM 16.
uint32_t LLVMExtraGetCallMemoryEffects(LLVMValueRef Call);

// whether a call site, function or argument only reads memory, or does not capture a
// pointer. For a call site, ArgNo is the (0-based) number of an argument, or -1 for the
// call itself. Queries on call sites take the attributes of the called function into
// account.
LLVMBool LLVMExtraOnlyReadsMemory(LLVMValueRef V, int ArgNo);
LLVMBool LLVMExtraDoesNotCapture(LLVMValueRef V, int ArgNo);
unsigned LLVMExtraGetArgNo(LLVMValueRef Arg);

// functions and global variables
// Dst and Src are functions, global variables, aliases or ifuncs, of the same kind
void LLVMExtraCopyAttributesFrom(LLVMValueRef Dst, LLVMValueRef Src);
LLVMBool LLVMExtraIsInterposable(LLVMValueRef GV);
// whether a global value is known to resolve to a definition in the same linkage unit
// (dso_local), and set that
LLVMBool LLVMExtraIsDSOLocal(LLVMValueRef GV);
void LLVMExtraSetDSOLocal(LLVMValueRef GV, LLVMBool Local);
// like LLVMAddFunction, but in the given address space instead of the program one
LLVMValueRef LLVMExtraAddFunctionInAddressSpace(LLVMModuleRef M, const char *Name,
                                                LLVMTypeRef FunctionTy, unsigned AddrSpace);
// like LLVMAddAlias2, but Aliasee may be NULL
LLVMValueRef LLVMExtraAddAlias(LLVMModuleRef M, LLVMTypeRef ValueTy, unsigned AddrSpace,
                               LLVMValueRef Aliasee, const char *Name);
void LLVMExtraEraseGlobalAlias(LLVMValueRef Alias);
// attach metadata to a global object, keeping existing attachments of the same kind (unlike
// LLVMGlobalSetMetadata, which replaces them)
void LLVMExtraGlobalAddMetadata(LLVMValueRef Global, unsigned KindID, LLVMMetadataRef MD);
const char *LLVMExtraGetComdatName(LLVMComdatRef C, size_t *Len);

// the declaration of an overloaded intrinsic named after the types of its signature, if
// its name doesn't match them (e.g., after changing address spaces), or NULL
LLVMValueRef LLVMExtraRemangleIntrinsicFunction(LLVMValueRef Fn);

// types
void LLVMExtraStructSetName(LLVMTypeRef StructTy, const char *Name);

// constants
void LLVMExtraRemoveDeadConstantUsers(LLVMValueRef C);
// a constant expression like CE, but with the given operands and type (or that of CE if
// Ty is NULL); SrcTy is the source element type of a GEP (NULL to keep that of CE)
LLVMValueRef LLVMExtraConstantExprGetWithOperands(LLVMValueRef CE, LLVMValueRef *Ops,
                                                  unsigned NumOps, LLVMTypeRef Ty,
                                                  LLVMTypeRef SrcTy);
// the mask of a shufflevector constant expression: returns its number of elements, and
// writes them to Mask if that isn't NULL (-1 for a poison element)
unsigned LLVMExtraConstantExprGetShuffleMask(LLVMValueRef CE, int *Mask);
// Constants that refer to a global value, which the C API reports as instructions or
// doesn't expose the global value of: returns the kind of constant, and the global value
// (and the block of a blockaddress) it refers to.
typedef enum {
  LLVMExtraNoGlobalReference = 0,
  LLVMExtraBlockAddressReference = 1,
  LLVMExtraDSOLocalEquivalentReference = 2,
  LLVMExtraNoCFIValueReference = 3
} LLVMExtraGlobalReferenceKind;
LLVMExtraGlobalReferenceKind LLVMExtraGetGlobalReference(LLVMValueRef C, LLVMValueRef *GV,
                                                         LLVMValueRef *BB);
LLVMValueRef LLVMExtraGetDSOLocalEquivalent(LLVMValueRef GV);
LLVMValueRef LLVMExtraGetNoCFIValue(LLVMValueRef GV);

// verify a function, returning true and the verifier's message (to be disposed of using
// LLVMDisposeMessage) if it is broken
LLVMBool LLVMExtraVerifyFunction(LLVMValueRef Fn, char **OutMessage);

// Constant ranges
//
// A range of integers of `NumBits` bits is passed as its lower (inclusive) and upper
// (exclusive) bound, as arrays of 64-bit words (least significant first); equal bounds
// denote the empty range when they are zero, and the full range when they are the maximum
// value. Results are written to output arrays of the same layout.
typedef enum {
  LLVMExtraNoUnsignedWrap = 1 << 0,
  LLVMExtraNoSignedWrap = 1 << 1,
} LLVMExtraNoWrapKind;
typedef enum {
  LLVMExtraSmallestRange,
  LLVMExtraUnsignedRange,
  LLVMExtraSignedRange,
} LLVMExtraPreferredRangeType;
// the range of the result of a binary operator applied to values of the given ranges,
// assuming the operation does not wrap as specified by `NoWrapKind` (a combination of
// `LLVMExtraNoWrapKind` flags). returns false if the opcode isn't a binary operator.
LLVMBool LLVMExtraConstantRangeBinaryOp(LLVMOpcode Opcode, unsigned NoWrapKind,
                                        unsigned NumBits, const uint64_t *LowerA,
                                        const uint64_t *UpperA, const uint64_t *LowerB,
                                        const uint64_t *UpperB, uint64_t *LowerOut,
                                        uint64_t *UpperOut);
// the range of the result of a trunc, zext or sext to `ResultBits` bits. returns false for
// other opcodes, or if the result width isn't valid for the cast.
LLVMBool LLVMExtraConstantRangeCastOp(LLVMOpcode Opcode, unsigned NumBits,
                                      const uint64_t *Lower, const uint64_t *Upper,
                                      unsigned ResultBits, uint64_t *LowerOut,
                                      uint64_t *UpperOut);
// a range that contains the intersection (or union) of the two ranges, preferring a
// result of the given type when there are multiple candidates
void LLVMExtraConstantRangeIntersectWith(unsigned NumBits, const uint64_t *LowerA,
                                         const uint64_t *UpperA, const uint64_t *LowerB,
                                         const uint64_t *UpperB,
                                         LLVMExtraPreferredRangeType Type, uint64_t *LowerOut,
                                         uint64_t *UpperOut);
void LLVMExtraConstantRangeUnionWith(unsigned NumBits, const uint64_t *LowerA,
                                     const uint64_t *UpperA, const uint64_t *LowerB,
                                     const uint64_t *UpperB, LLVMExtraPreferredRangeType Type,
                                     uint64_t *LowerOut, uint64_t *UpperOut);
// the smallest range containing every value X for which `X pred Y` holds for some
// (allowed) or for all (satisfying) Y in the given range
void LLVMExtraConstantRangeMakeICmpRegion(LLVMIntPredicate Predicate, LLVMBool Satisfying,
                                          unsigned NumBits, const uint64_t *Lower,
                                          const uint64_t *Upper, uint64_t *LowerOut,
                                          uint64_t *UpperOut);
// conversions between known bits (as masks of the bits that are known to be zero and one)
// and ranges
void LLVMExtraConstantRangeFromKnownBits(unsigned NumBits, const uint64_t *Zero,
                                         const uint64_t *One, LLVMBool Signed,
                                         uint64_t *LowerOut, uint64_t *UpperOut);
void LLVMExtraConstantRangeToKnownBits(unsigned NumBits, const uint64_t *Lower,
                                       const uint64_t *Upper, uint64_t *ZeroOut,
                                       uint64_t *OneOut);
// whether range A contains all values of range B
LLVMBool LLVMExtraConstantRangeContains(unsigned NumBits, const uint64_t *LowerA,
                                        const uint64_t *UpperA, const uint64_t *LowerB,
                                        const uint64_t *UpperB);
// the range of `!range` metadata (the union of its ranges): returns its bit width, and if
// `Lower` and `Upper` are not NULL, writes its bounds. Returns 0 if the metadata is not a
// valid list of ranges.
unsigned LLVMExtraGetConstantRangeFromMetadata(LLVMMetadataRef MD, uint64_t *Lower,
                                               uint64_t *Upper);
// `!range` metadata for a range, which must not be empty or full
LLVMMetadataRef LLVMExtraCreateRangeMetadata(LLVMContextRef C, unsigned NumBits,
                                             const uint64_t *Lower, const uint64_t *Upper);
#if LLVM_VERSION_MAJOR >= 19
// the value of a constant range attribute: its bit width, and if `Lower` and `Upper` are
// not NULL, its bounds
unsigned LLVMExtraGetConstantRangeAttributeValue(LLVMAttributeRef A, uint64_t *Lower,
                                                 uint64_t *Upper);
#endif

// AssumptionCache: the llvm.assume calls of a function, also indexed by the values they
// affect. The getters write the assumptions to `Assumes` (if not NULL) and return their
// number; for the assumptions affecting a value, `Indices` receives the index of the operand
// bundle that affects the value, or -1 if it's the condition of the assumption.
typedef struct LLVMOpaqueAssumptionCache *LLVMAssumptionCacheRef;
unsigned LLVMExtraAssumptionCacheGetAssumptions(LLVMAssumptionCacheRef AC,
                                                LLVMValueRef *Assumes);
unsigned LLVMExtraAssumptionCacheGetAssumptionsFor(LLVMAssumptionCacheRef AC, LLVMValueRef V,
                                                   LLVMValueRef *Assumes, int *Indices);
// register a new llvm.assume call; returns false if it isn't one
LLVMBool LLVMExtraAssumptionCacheRegisterAssumption(LLVMAssumptionCacheRef AC,
                                                    LLVMValueRef Assume);
void LLVMExtraAssumptionCacheClear(LLVMAssumptionCacheRef AC);

// ValueTracking. The assumption cache, context instruction and dominator tree are optional
// (NULL). The data layout defaults to that of the module containing the context instruction
// or the value. The range and known bits are written as for constant ranges, with the bit
// width of the (element type of the) value; the functions return false if the value is not
// an integer (or vector of integers), or if there is no data layout when one is needed.
LLVMBool LLVMExtraComputeConstantRange(LLVMValueRef V, LLVMBool ForSigned,
                                       LLVMBool UseInstrInfo, LLVMAssumptionCacheRef AC,
                                       LLVMValueRef CxtI, LLVMDominatorTreeRef DT,
                                       LLVMTargetDataRef DL, uint64_t *Lower,
                                       uint64_t *Upper);
LLVMBool LLVMExtraComputeKnownBits(LLVMValueRef V, LLVMBool UseInstrInfo,
                                   LLVMAssumptionCacheRef AC, LLVMValueRef CxtI,
                                   LLVMDominatorTreeRef DT, LLVMTargetDataRef DL,
                                   uint64_t *Zero, uint64_t *One);
LLVMBool LLVMExtraIsValidAssumeForContext(LLVMValueRef Assume, LLVMValueRef CxtI,
                                          LLVMDominatorTreeRef DT);
LLVMBool LLVMExtraIsGuaranteedNotToBePoison(LLVMValueRef V, LLVMAssumptionCacheRef AC,
                                            LLVMValueRef CxtI, LLVMDominatorTreeRef DT);
LLVMBool LLVMExtraProgramUndefinedIfPoison(LLVMValueRef Inst);
LLVMBool LLVMExtraIsGuaranteedNotToBeUndefOrPoison(LLVMValueRef V,
                                                   LLVMAssumptionCacheRef AC,
                                                   LLVMValueRef CxtI,
                                                   LLVMDominatorTreeRef DT);
// facts about a value that value tracking can prove
typedef enum {
  LLVMExtraKnownNonNegative,
  LLVMExtraKnownPositive,
  LLVMExtraKnownNonZero,
} LLVMExtraKnownFact;
// check whether a fact is known for a value, storing the result in *Known. Returns false
// if no data layout is available (given, or of the module containing CxtI or V).
LLVMBool LLVMExtraIsKnown(LLVMExtraKnownFact Fact, LLVMValueRef V, LLVMBool UseInstrInfo,
                          LLVMAssumptionCacheRef AC, LLVMValueRef CxtI,
                          LLVMDominatorTreeRef DT, LLVMTargetDataRef DL, LLVMBool *Known);
// the number of bits that are known to be equal to the sign bit (including it), or 0 if
// no data layout is available
unsigned LLVMExtraComputeNumSignBits(LLVMValueRef V, LLVMBool UseInstrInfo,
                                     LLVMAssumptionCacheRef AC, LLVMValueRef CxtI,
                                     LLVMDominatorTreeRef DT, LLVMTargetDataRef DL);

// LazyValueInfo: ranges of integer values at a context instruction, on an edge between two
// blocks (optionally at a context instruction in the destination), or at a use (LLVM 17+).
// The range is written as for constant ranges; the functions return false if the value is
// not an integer (or vector of integers).
typedef struct LLVMOpaqueLazyValueInfo *LLVMLazyValueInfoRef;
LLVMBool LLVMExtraLazyValueInfoGetConstantRange(LLVMLazyValueInfoRef LVI, LLVMValueRef V,
                                                LLVMValueRef CxtI, LLVMBool UndefAllowed,
                                                uint64_t *Lower, uint64_t *Upper);
LLVMBool LLVMExtraLazyValueInfoGetConstantRangeOnEdge(LLVMLazyValueInfoRef LVI,
                                                      LLVMValueRef V, LLVMBasicBlockRef From,
                                                      LLVMBasicBlockRef To,
                                                      LLVMValueRef CxtI, uint64_t *Lower,
                                                      uint64_t *Upper);
#if LLVM_VERSION_MAJOR >= 16
LLVMBool LLVMExtraLazyValueInfoGetConstantRangeAtUse(LLVMLazyValueInfoRef LVI, LLVMUseRef U,
                                                     LLVMBool UndefAllowed, uint64_t *Lower,
                                                     uint64_t *Upper);
#endif

// ScalarEvolution: symbolic expressions (SCEVs) for integer and pointer values, which are
// owned by the analysis.
typedef struct LLVMOpaqueScalarEvolution *LLVMScalarEvolutionRef;
typedef struct LLVMOpaqueSCEV *LLVMSCEVRef;
typedef struct LLVMOpaqueLoop *LLVMLoopRef;
typedef enum {
  LLVMExtraSCEVConstantKind,
  LLVMExtraSCEVTruncateKind,
  LLVMExtraSCEVZeroExtendKind,
  LLVMExtraSCEVSignExtendKind,
  LLVMExtraSCEVAddKind,
  LLVMExtraSCEVMulKind,
  LLVMExtraSCEVUDivKind,
  LLVMExtraSCEVAddRecKind,
  LLVMExtraSCEVUMaxKind,
  LLVMExtraSCEVSMaxKind,
  LLVMExtraSCEVUMinKind,
  LLVMExtraSCEVSMinKind,
  LLVMExtraSCEVSequentialUMinKind,
  LLVMExtraSCEVUnknownKind,
  LLVMExtraSCEVCouldNotComputeKind,
  LLVMExtraSCEVVScaleKind,
  LLVMExtraSCEVPtrToIntKind,
  // kinds of expressions that are not known to LLVMExtra
  LLVMExtraSCEVOtherKind,
} LLVMExtraSCEVKind;
LLVMBool LLVMExtraScalarEvolutionIsSCEVable(LLVMScalarEvolutionRef SE, LLVMTypeRef Ty);
LLVMSCEVRef LLVMExtraScalarEvolutionGetSCEV(LLVMScalarEvolutionRef SE, LLVMValueRef V);
// build expressions; returns NULL if the operands have incompatible types (or if one of
// them is could-not-compute)
LLVMSCEVRef LLVMExtraScalarEvolutionGetAddExpr(LLVMScalarEvolutionRef SE, LLVMSCEVRef *Ops,
                                               unsigned NumOps);
LLVMSCEVRef LLVMExtraScalarEvolutionGetMinusSCEV(LLVMScalarEvolutionRef SE, LLVMSCEVRef LHS,
                                                 LLVMSCEVRef RHS);
LLVMSCEVRef LLVMExtraScalarEvolutionGetMulExpr(LLVMScalarEvolutionRef SE, LLVMSCEVRef *Ops,
                                               unsigned NumOps);
// a truncation, zero or sign extension of an integer expression to an integer type, which
// needs to be narrower or wider respectively; returns NULL otherwise
LLVMSCEVRef LLVMExtraScalarEvolutionGetCastExpr(LLVMScalarEvolutionRef SE, LLVMOpcode Opcode,
                                                LLVMSCEVRef S, LLVMTypeRef Ty);
LLVMBool LLVMExtraScalarEvolutionIsLoopInvariant(LLVMScalarEvolutionRef SE, LLVMSCEVRef S,
                                                 LLVMLoopRef L);
// the number of times the backedge of a loop is taken: exactly, at most (as a constant), or
// at most (as an expression); could-not-compute if unknown
typedef enum {
  LLVMExtraExactBackedgeTakenCount,
  LLVMExtraConstantMaxBackedgeTakenCount,
  LLVMExtraSymbolicMaxBackedgeTakenCount,
} LLVMExtraBackedgeTakenCountKind;
LLVMSCEVRef LLVMExtraScalarEvolutionGetBackedgeTakenCount(LLVMScalarEvolutionRef SE,
                                                          LLVMLoopRef L,
                                                          LLVMExtraBackedgeTakenCountKind Kind);
// the step of an add recurrence, or NULL for other expressions
LLVMSCEVRef LLVMExtraSCEVAddRecGetStepRecurrence(LLVMScalarEvolutionRef SE, LLVMSCEVRef S);
// the no-wrap flags of an n-ary expression (SCEV::NoWrapFlags: 1 for no self-wrap, 2 for
// no unsigned wrap, 4 for no signed wrap), or 0 for other expressions
unsigned LLVMExtraSCEVGetNoWrapFlags(LLVMSCEVRef S);
// the signed or unsigned range of an expression, written as for constant ranges if `Lower`
// and `Upper` are not NULL; returns the bit width of the range, or 0 for could-not-compute
unsigned LLVMExtraScalarEvolutionGetRange(LLVMScalarEvolutionRef SE, LLVMSCEVRef S,
                                          LLVMBool Signed, uint64_t *Lower, uint64_t *Upper);
LLVMExtraSCEVKind LLVMExtraSCEVGetKind(LLVMSCEVRef S);
// the type of an expression, or NULL for could-not-compute
LLVMTypeRef LLVMExtraSCEVGetType(LLVMSCEVRef S);
// the operands of an expression, written to `Ops` if not NULL; returns their number
unsigned LLVMExtraSCEVGetOperands(LLVMSCEVRef S, LLVMSCEVRef *Ops);
// the value of a constant or unknown expression, or NULL for other expressions
LLVMValueRef LLVMExtraSCEVGetValue(LLVMSCEVRef S);
// the loop of an add recurrence, or NULL for other expressions
LLVMLoopRef LLVMExtraSCEVAddRecGetLoop(LLVMSCEVRef S);
// whether an expression contains a subexpression of the given kind (including itself)
LLVMBool LLVMExtraSCEVContains(LLVMSCEVRef S, LLVMExtraSCEVKind Kind);
char *LLVMExtraPrintSCEVToString(LLVMSCEVRef S);

// LoopInfo: the natural loops of a function
typedef struct LLVMOpaqueLoopInfo *LLVMLoopInfoRef;
// the innermost loop containing a block, or NULL
LLVMLoopRef LLVMExtraLoopInfoGetLoopFor(LLVMLoopInfoRef LI, LLVMBasicBlockRef BB);
LLVMBasicBlockRef LLVMExtraLoopGetHeader(LLVMLoopRef L);
// the loop containing a loop, or NULL for an outermost loop
LLVMLoopRef LLVMExtraLoopGetParent(LLVMLoopRef L);
unsigned LLVMExtraLoopGetDepth(LLVMLoopRef L);
LLVMBool LLVMExtraLoopContains(LLVMLoopRef L, LLVMBasicBlockRef BB);
// the blocks of a loop (including those of nested loops), and its immediate subloops
unsigned LLVMExtraLoopGetNumBlocks(LLVMLoopRef L);
LLVMBasicBlockRef LLVMExtraLoopGetBlock(LLVMLoopRef L, unsigned Index);
unsigned LLVMExtraLoopGetNumSubLoops(LLVMLoopRef L);
LLVMLoopRef LLVMExtraLoopGetSubLoop(LLVMLoopRef L, unsigned Index);
// lists of a loop's unique exit blocks (outside of the loop), or of the outermost loops of
// a function: written to the array if it is not NULL, returning their number
unsigned LLVMExtraLoopGetUniqueExitBlocks(LLVMLoopRef L, LLVMBasicBlockRef *Blocks);
unsigned LLVMExtraLoopInfoGetTopLevelLoops(LLVMLoopInfoRef LI, LLVMLoopRef *Loops);
// the latch and preheader of a loop, or NULL if there is no single one
LLVMBasicBlockRef LLVMExtraLoopGetLatch(LLVMLoopRef L);
LLVMBasicBlockRef LLVMExtraLoopGetPreheader(LLVMLoopRef L);
// whether a value is defined outside of a loop
LLVMBool LLVMExtraLoopIsLoopInvariant(LLVMLoopRef L, LLVMValueRef V);
// the loop ID (the `!llvm.loop` node of the latches' terminators) of a loop, or NULL if
// the latches don't agree on a valid one, and set it on every latch (NULL to remove it)
LLVMMetadataRef LLVMExtraLoopGetLoopID(LLVMLoopRef L);
void LLVMExtraLoopSetLoopID(LLVMLoopRef L, LLVMMetadataRef LoopID);
// the debug location of the start of a loop (`Loop::getStartLoc`), or NULL
LLVMMetadataRef LLVMExtraLoopGetStartLoc(LLVMLoopRef L);

// forget what scalar evolution knows about a value (and the values that use it), about a
// loop (and its nested loops), or about which expressions are invariant in which loops,
// after a pass changed them
void LLVMExtraScalarEvolutionForgetValue(LLVMScalarEvolutionRef SE, LLVMValueRef V);
void LLVMExtraScalarEvolutionForgetLoop(LLVMScalarEvolutionRef SE, LLVMLoopRef L);
void LLVMExtraScalarEvolutionForgetLoopDispositions(LLVMScalarEvolutionRef SE);

// whether an instruction can be executed without the conditions that guard it, i.e., it
// has no side effects and cannot trap; the context instruction, assumption cache (only
// used since LLVM 16) and dominator tree are optional
LLVMBool LLVMExtraIsSafeToSpeculativelyExecute(LLVMValueRef Inst, LLVMValueRef CxtI,
                                               LLVMAssumptionCacheRef AC,
                                               LLVMDominatorTreeRef DT);

// MemorySSA: verify its consistency with the IR (only in builds of LLVM with assertions,
// which abort if it is inconsistent)
typedef struct LLVMOpaqueMemorySSA *LLVMMemorySSARef;
void LLVMExtraMemorySSAVerify(LLVMMemorySSARef MSSA);
// the accesses of MemorySSA, which it owns: a MemoryUse or MemoryDef for an instruction that
// reads or writes memory, a MemoryPhi where definitions merge at the start of a block, and
// the live-on-entry definition (a MemoryDef without instruction) for the state of memory
// on entry of the function
typedef struct LLVMOpaqueMemoryAccess *LLVMMemoryAccessRef;
typedef enum {
  LLVMExtraMemoryUse,
  LLVMExtraMemoryDef,
  LLVMExtraMemoryPhi,
} LLVMExtraMemoryAccessKind;
// the access of an instruction, or the phi of a block, or NULL if there is none
LLVMMemoryAccessRef LLVMExtraMemorySSAGetInstructionAccess(LLVMMemorySSARef MSSA,
                                                           LLVMValueRef Inst);
LLVMMemoryAccessRef LLVMExtraMemorySSAGetBlockPhi(LLVMMemorySSARef MSSA,
                                                  LLVMBasicBlockRef BB);
LLVMMemoryAccessRef LLVMExtraMemorySSAGetLiveOnEntryDef(LLVMMemorySSARef MSSA);
// the accesses of a block, in order (starting with its phi), written to the array if it is
// not NULL; returns their number
unsigned LLVMExtraMemorySSAGetBlockAccesses(LLVMMemorySSARef MSSA, LLVMBasicBlockRef BB,
                                            LLVMMemoryAccessRef *Accesses);
LLVMExtraMemoryAccessKind LLVMExtraMemoryAccessGetKind(LLVMMemoryAccessRef MA);
LLVMBasicBlockRef LLVMExtraMemoryAccessGetBlock(LLVMMemoryAccessRef MA);
// the instruction and defining access of a use or definition (NULL for live-on-entry)
LLVMValueRef LLVMExtraMemoryUseOrDefGetInstruction(LLVMMemoryAccessRef MA);
LLVMMemoryAccessRef LLVMExtraMemoryUseOrDefGetDefiningAccess(LLVMMemoryAccessRef MA);
unsigned LLVMExtraMemoryPhiGetNumIncoming(LLVMMemoryAccessRef MA);
LLVMMemoryAccessRef LLVMExtraMemoryPhiGetIncomingAccess(LLVMMemoryAccessRef MA,
                                                       unsigned Index);
LLVMBasicBlockRef LLVMExtraMemoryPhiGetIncomingBlock(LLVMMemoryAccessRef MA, unsigned Index);
char *LLVMExtraPrintMemoryAccessToString(LLVMMemoryAccessRef MA);
// MemorySSAUpdater: keeps MemorySSA valid while a pass moves, creates and removes memory
// operations. It refers to the MemorySSA it was created for, which must outlive it.
typedef struct LLVMOpaqueMemorySSAUpdater *LLVMMemorySSAUpdaterRef;
typedef enum {
  LLVMExtraMemorySSABeginning,
  LLVMExtraMemorySSAEnd,
  LLVMExtraMemorySSABeforeTerminator,
} LLVMExtraMemorySSAInsertionPlace;
LLVMMemorySSAUpdaterRef LLVMExtraCreateMemorySSAUpdater(LLVMMemorySSARef MSSA);
void LLVMExtraDisposeMemorySSAUpdater(LLVMMemorySSAUpdaterRef U);
// remove the access of an instruction that is about to be erased
void LLVMExtraMemorySSAUpdaterRemoveMemoryAccess(LLVMMemorySSAUpdaterRef U,
                                                 LLVMMemoryAccessRef MA,
                                                 LLVMBool OptimizePhis);
// move the access of an instruction that was moved to another place
void LLVMExtraMemorySSAUpdaterMoveToPlace(LLVMMemorySSAUpdaterRef U, LLVMMemoryAccessRef What,
                                          LLVMBasicBlockRef BB,
                                          LLVMExtraMemorySSAInsertionPlace Place);
void LLVMExtraMemorySSAUpdaterMoveBefore(LLVMMemorySSAUpdaterRef U, LLVMMemoryAccessRef What,
                                         LLVMMemoryAccessRef Where);
void LLVMExtraMemorySSAUpdaterMoveAfter(LLVMMemorySSAUpdaterRef U, LLVMMemoryAccessRef What,
                                        LLVMMemoryAccessRef Where);
// create the access of a new instruction, with the given defining access (or NULL), at a
// place in its block or before or after another access in it. Returns NULL (without
// creating anything) if MemorySSA does not model the instruction as accessing memory. The
// access must then be inserted with `InsertDef` or `InsertUse`, unless it has the correct
// defining access already.
LLVMMemoryAccessRef LLVMExtraMemorySSAUpdaterCreateMemoryAccessInBB(
    LLVMMemorySSAUpdaterRef U, LLVMValueRef Inst, LLVMMemoryAccessRef Definition,
    LLVMBasicBlockRef BB, LLVMExtraMemorySSAInsertionPlace Place);
LLVMMemoryAccessRef LLVMExtraMemorySSAUpdaterCreateMemoryAccessBefore(
    LLVMMemorySSAUpdaterRef U, LLVMValueRef Inst, LLVMMemoryAccessRef Definition,
    LLVMMemoryAccessRef InsertPt);
LLVMMemoryAccessRef LLVMExtraMemorySSAUpdaterCreateMemoryAccessAfter(
    LLVMMemorySSAUpdaterRef U, LLVMValueRef Inst, LLVMMemoryAccessRef Definition,
    LLVMMemoryAccessRef InsertPt);
// insert a new definition or use into MemorySSA: compute its defining access, and make the
// accesses that it now dominates use it, inserting phis as needed
void LLVMExtraMemorySSAUpdaterInsertDef(LLVMMemorySSAUpdaterRef U, LLVMMemoryAccessRef Def,
                                        LLVMBool RenameUses);
void LLVMExtraMemorySSAUpdaterInsertUse(LLVMMemorySSAUpdaterRef U, LLVMMemoryAccessRef Use,
                                        LLVMBool RenameUses);

// the blocks of a loop in reverse post-order of a depth-first search from its header that
// does not follow back edges (`LoopBlocksRPO`), written to the array if it is not NULL;
// returns their number
unsigned LLVMExtraLoopGetBlocksRPO(LLVMLoopRef L, LLVMLoopInfoRef LI,
                                   LLVMBasicBlockRef *Blocks);

// Custom loop passes, which run in a loop pass manager (`loop(...)` or `loop-mssa(...)`),
// or on their own if their name is the first of a pipeline (like LLVM's loop passes). The
// callback receives the loop, the loop analysis manager, the standard analysis results of
// the loop pass manager, the updater of its worklist, and an output object that it sets
// (with `LLVMExtraSetLoopPreservedAnalyses`) to the analyses that remain valid. It starts
// out as preserving nothing but MemorySSA (when the loop pass manager uses it), which is
// what a pass that failed should report: the loop pass manager aborts the process if a
// pass does not preserve MemorySSA. Once a custom pass failed (see
// `LLVMExtraPassBuilderExtensionsAbort`), the callback is not called anymore.
typedef struct LLVMOpaqueLoopAnalysisManager *LLVMLoopAnalysisManagerRef;
typedef struct LLVMOpaqueLoopStandardAnalysisResults *LLVMLoopStandardAnalysisResultsRef;
typedef struct LLVMOpaqueLPMUpdater *LLVMLPMUpdaterRef;
typedef void (*LLVMJuliaLoopPassCallback)(LLVMLoopRef L, LLVMLoopAnalysisManagerRef AM,
                                          LLVMLoopStandardAnalysisResultsRef AR,
                                          LLVMLPMUpdaterRef U, LLVMPreservedAnalysesRef PA,
                                          void *Thunk);
void LLVMExtraPassBuilderExtensionsRegisterLoopPass(LLVMPassBuilderExtensionsRef Extensions,
                                                    const char *PassName,
                                                    LLVMJuliaLoopPassCallback Callback,
                                                    void *Thunk, LLVMBool Required);
// like the parametrized module and function passes
void LLVMExtraPassBuilderExtensionsRegisterParametrizedLoopPass(
    LLVMPassBuilderExtensionsRef Extensions, const char *PassName,
    LLVMJuliaLoopPassCallback Callback, LLVMJuliaPassParametersCallback ParametersCallback,
    void *Thunk, LLVMBool Required);
// the standard analyses that the loop pass manager provides to loop passes, of which it
// keeps the ones that are always available up to date with the help of the passes
typedef enum {
  LLVMExtraLoopAAResults,
  LLVMExtraLoopAssumptionCache,
  LLVMExtraLoopDominatorTree,
  LLVMExtraLoopLoopInfo,
  LLVMExtraLoopScalarEvolution,
  LLVMExtraLoopTargetLibraryInfo,
  LLVMExtraLoopTargetTransformInfo,
  // only available before LLVM 22, and only when requested by a pass of the pipeline
  LLVMExtraLoopBlockFrequencyInfo,
  LLVMExtraLoopBranchProbabilityInfo,
  // only available in a `loop-mssa` pipeline
  LLVMExtraLoopMemorySSA,
} LLVMExtraLoopStandardAnalysis;
// the result of one of the standard analyses (e.g. a `DominatorTree *`), or NULL if it is
// not available
void *LLVMExtraLoopStandardAnalysisResultsGet(LLVMLoopStandardAnalysisResultsRef AR,
                                              LLVMExtraLoopStandardAnalysis Analysis);
// set the analyses preserved by a loop pass: everything (`All`), or the analyses that a
// loop pass that changed the loop keeps up to date (`getLoopPassPreservedAnalyses()`: the
// dominator tree, loop info and scalar evolution), together with the CFG analyses and
// MemorySSA if requested, or nothing at all (if no argument is set)
void LLVMExtraSetLoopPreservedAnalyses(LLVMPreservedAnalysesRef PA, LLVMBool All,
                                       LLVMBool LoopAnalyses, LLVMBool CFG, LLVMBool MSSA);

// dominance of uses and blocks
LLVMBool LLVMExtraDominatorTreeInstructionDominatesUse(LLVMDominatorTreeRef Tree,
                                                       LLVMValueRef Inst, LLVMUseRef U);
LLVMBool LLVMExtraDominatorTreeBlockDominates(LLVMDominatorTreeRef Tree, LLVMBasicBlockRef A,
                                              LLVMBasicBlockRef B);
LLVMBool LLVMExtraDominatorTreeInstructionDominatesBlock(LLVMDominatorTreeRef Tree,
                                                         LLVMValueRef Inst,
                                                         LLVMBasicBlockRef BB);
LLVMBool LLVMExtraDominatorTreeIsReachableFromEntry(LLVMDominatorTreeRef Tree,
                                                    LLVMBasicBlockRef BB);
// recompute a dominator tree for the current CFG of a function
void LLVMExtraDominatorTreeRecalculate(LLVMDominatorTreeRef Tree, LLVMValueRef F);
// the nodes of a (post-)dominator tree (`DomTreeNode`), owned by the tree
typedef struct LLVMOpaqueDomTreeNode *LLVMDomTreeNodeRef;
// write the node of a block to Node, or NULL if the tree has none (e.g., for an unreachable
// block). Returns false if the block is not part of the function of the tree.
LLVMBool LLVMExtraDominatorTreeGetNode(LLVMDominatorTreeRef Tree, LLVMBasicBlockRef BB,
                                       LLVMDomTreeNodeRef *Node);
LLVMBool LLVMExtraPostDominatorTreeGetNode(LLVMPostDominatorTreeRef Tree,
                                           LLVMBasicBlockRef BB, LLVMDomTreeNodeRef *Node);
LLVMBool LLVMExtraDominatorTreeNodeDominates(LLVMDominatorTreeRef Tree, LLVMDomTreeNodeRef A,
                                             LLVMDomTreeNodeRef B);
LLVMBool LLVMExtraPostDominatorTreeNodeDominates(LLVMPostDominatorTreeRef Tree,
                                                 LLVMDomTreeNodeRef A, LLVMDomTreeNodeRef B);
// the block of a node, or NULL for the virtual root of a post-dominator tree
LLVMBasicBlockRef LLVMExtraDomTreeNodeGetBlock(LLVMDomTreeNodeRef N);
// the immediate dominator of a node, or NULL for a root
LLVMDomTreeNodeRef LLVMExtraDomTreeNodeGetIDom(LLVMDomTreeNodeRef N);
// the nodes that a node immediately dominates, written to the array if it is not NULL;
// returns their number. LLVM 23 keeps them in a linked list, so they can't be indexed.
unsigned LLVMExtraDomTreeNodeGetChildren(LLVMDomTreeNodeRef N, LLVMDomTreeNodeRef *Children);
// split the block containing `SplitBefore` before it, and insert a conditional branch on
// `Cond` to a new block that ends with a branch to the tail of the split block (or with an
// unreachable). Returns the terminator of the new block. The conditional branch gets
// `!prof` branch weights if NumBranchWeights is not 0. If `Tree` is not NULL, it is
// updated for the changes to the CFG; returns NULL (without changing anything) if it is
// not a tree for the current entry block of the function containing `SplitBefore`.
LLVMValueRef LLVMExtraSplitBlockAndInsertIfThen(LLVMValueRef Cond, LLVMValueRef SplitBefore,
                                                LLVMBool Unreachable,
                                                const unsigned *BranchWeights,
                                                unsigned NumBranchWeights,
                                                LLVMDominatorTreeRef Tree);
// like LLVMExtraSplitBlockAndInsertIfThen, but branching to one of two new blocks, whose
// terminators are written to ThenTerm and ElseTerm. Returns false (without changing
// anything) if `Tree` is not a tree for the function containing `SplitBefore`.
LLVMBool LLVMExtraSplitBlockAndInsertIfThenElse(LLVMValueRef Cond, LLVMValueRef SplitBefore,
                                                const unsigned *BranchWeights,
                                                unsigned NumBranchWeights,
                                                LLVMDominatorTreeRef Tree,
                                                LLVMValueRef *ThenTerm,
                                                LLVMValueRef *ElseTerm);

// whether an instruction is unused and has no side effects, and delete such an instruction
// together with the operands that become trivially dead (returns false if the instruction
// is not trivially dead)
LLVMBool LLVMExtraIsInstructionTriviallyDead(LLVMValueRef Inst);
LLVMBool LLVMExtraRecursivelyDeleteTriviallyDeadInstructions(LLVMValueRef Inst);
// delete the instructions that are trivially dead, and their operands that become trivially
// dead as a result, recursively. Instructions that are not trivially dead, or that are
// deleted while processing others, are skipped. Returns whether any were deleted.
LLVMBool LLVMExtraRecursivelyDeleteTriviallyDeadInstructionsPermissive(LLVMValueRef *Insts,
                                                                       unsigned NumInsts);
// whether an alloca is only loaded from and stored to in ways that let PromoteMemToReg
// replace it by SSA values
LLVMBool LLVMExtraIsAllocaPromotable(LLVMValueRef Alloca);
// promote allocas of one function, which must all be promotable, to SSA values, inserting
// phis. The CFG is unchanged, so `Tree` stays valid; `AC` may be NULL. Returns false
// (without changing anything) if `Tree` is not a tree for the current entry block of the
// function.
LLVMBool LLVMExtraPromoteMemToReg(LLVMValueRef *Allocas, unsigned NumAllocas,
                                  LLVMDominatorTreeRef Tree, LLVMAssumptionCacheRef AC);
// fold a cast of a constant, storing the result in *Result, or NULL if it cannot be
// folded. Returns false if the cast is invalid.
LLVMBool LLVMExtraConstantFoldCastOperand(LLVMOpcode Opcode, LLVMValueRef C,
                                          LLVMTypeRef DestTy, LLVMTargetDataRef TD,
                                          LLVMValueRef *Result);
// simplify an instruction, like InstSimplify, without changing it: returns a simpler value
// that it is equivalent to, or NULL
LLVMValueRef LLVMExtraSimplifyInstruction(LLVMValueRef Inst);

// split a basic block before an instruction (with the head bit of the iterator, as for
// LLVMExtraMoveInstruction), moving the instructions from there on to a new block that the
// original one branches to, like BasicBlock::splitBasicBlock. Returns the new block.
LLVMBasicBlockRef LLVMExtraSplitBasicBlock(LLVMBasicBlockRef BB, LLVMValueRef Before,
                                           LLVMBool Head, const char *Name);
// inline a call site, like InlineFunction (without updating a call graph or using alias
// analysis). Returns whether the call was inlined; if not, nothing is changed, and if
// FailureReason is not NULL, it is set to a message (to be disposed of using
// LLVMDisposeMessage) that describes why. Like InlineFunction, this doesn't check whether
// the body of the called function can be inlined (see LLVMExtraIsInlineViable).
LLVMBool LLVMExtraInlineFunction(LLVMValueRef Call, LLVMBool MergeAttributes,
                                 LLVMBool InsertLifetime, char **FailureReason);
// whether the body of a function can be inlined into other functions, like isInlineViable;
// if not, and FailureReason is not NULL, it is set to a message (to be disposed of using
// LLVMDisposeMessage) that describes why.
LLVMBool LLVMExtraIsInlineViable(LLVMValueRef Fn, char **FailureReason);

// target triples, parsed like llvm::Triple(Str) (without normalizing them). The names of
// the components are those of llvm::Triple::get*TypeName.
const char *LLVMExtraTripleGetArchTypeName(const char *Triple);
const char *LLVMExtraTripleGetVendorTypeName(const char *Triple);
const char *LLVMExtraTripleGetOSTypeName(const char *Triple);
const char *LLVMExtraTripleGetEnvironmentTypeName(const char *Triple);
const char *LLVMExtraTripleGetObjectFormatTypeName(const char *Triple);
LLVMBool LLVMExtraTripleIsX86(const char *Triple);
LLVMBool LLVMExtraTripleIsAArch64(const char *Triple);
LLVMBool LLVMExtraTripleIsARM(const char *Triple);
LLVMBool LLVMExtraTripleIsThumb(const char *Triple);
LLVMBool LLVMExtraTripleIsRISCV(const char *Triple);
LLVMBool LLVMExtraTripleIsPPC(const char *Triple);
LLVMBool LLVMExtraTripleIsNVPTX(const char *Triple);
LLVMBool LLVMExtraTripleIsAMDGPU(const char *Triple);
LLVMBool LLVMExtraTripleIsSPIRV(const char *Triple);
LLVMBool LLVMExtraTripleIsWasm(const char *Triple);
LLVMBool LLVMExtraTripleIsOSDarwin(const char *Triple);
LLVMBool LLVMExtraTripleIsOSWindows(const char *Triple);
LLVMBool LLVMExtraTripleIsOSLinux(const char *Triple);

// subtarget information (llvm::MCSubtargetInfo): the CPU and features of a target, as
// LLVM's tables for that target describe them. A subtarget that is created has to be
// disposed of; the subtarget of a function under a target machine belongs to the target
// machine. The strings that are returned live as long as the subtarget.
typedef struct LLVMOpaqueMCSubtargetInfo *LLVMMCSubtargetInfoRef;
LLVMMCSubtargetInfoRef LLVMExtraCreateMCSubtargetInfo(LLVMTargetRef T, const char *Triple,
                                                      const char *CPU, const char *Features);
void LLVMExtraDisposeMCSubtargetInfo(LLVMMCSubtargetInfoRef STI);
LLVMMCSubtargetInfoRef LLVMExtraGetTargetMachineSubtargetInfo(LLVMTargetMachineRef TM,
                                                              LLVMValueRef F);
const char *LLVMExtraMCSubtargetInfoGetTriple(LLVMMCSubtargetInfoRef STI);
const char *LLVMExtraMCSubtargetInfoGetCPU(LLVMMCSubtargetInfoRef STI);
const char *LLVMExtraMCSubtargetInfoGetFeatureString(LLVMMCSubtargetInfoRef STI);
unsigned LLVMExtraMCSubtargetInfoGetNumProcessorFeatures(LLVMMCSubtargetInfoRef STI);
const char *LLVMExtraMCSubtargetInfoGetProcessorFeatureName(LLVMMCSubtargetInfoRef STI,
                                                            unsigned Index);
// whether the target has a feature of the given name (without a '+' or '-' flag), and if
// so, whether the subtarget has it enabled
LLVMBool LLVMExtraMCSubtargetInfoLookupFeature(LLVMMCSubtargetInfoRef STI, const char *Name,
                                               LLVMBool *Enabled);
// the processors that the target knows about, sorted by name, without their aliases
unsigned LLVMExtraMCSubtargetInfoGetNumProcessors(LLVMMCSubtargetInfoRef STI);
const char *LLVMExtraMCSubtargetInfoGetProcessorName(LLVMMCSubtargetInfoRef STI,
                                                     unsigned Index);
// whether the target knows a processor (or, since LLVM 24, an alias of one) of this name
LLVMBool LLVMExtraMCSubtargetInfoIsCPUValid(LLVMMCSubtargetInfoRef STI, const char *CPU);

LLVM_C_EXTERN_C_END
#endif
