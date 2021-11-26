//===- AntiPIROP.cpp - add anti-debugging protection --------*- C++ -*-===//
//
// Part of the LLVM Project, under the Apache License v2.0 with LLVM Exceptions.
// See https://llvm.org/LICENSE.txt for license information.
// SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception
//
//===----------------------------------------------------------------------===//
//
// This pass ...
//
//===----------------------------------------------------------------------===//

#include "llvm/ADT/Hashing.h"
#include "llvm/ADT/SmallVector.h"
#include "llvm/ADT/StringRef.h"
#include "llvm/IR/EHPersonalities.h"
#include "llvm/IR/DerivedTypes.h"
#include "llvm/IR/Function.h"
#include "llvm/IR/GlobalVariable.h"
#include "llvm/IR/IRBuilder.h"
#include "llvm/IR/InstrTypes.h"
#include "llvm/IR/Instruction.h"
#include "llvm/IR/Instructions.h"
#include "llvm/IR/InstVisitor.h"
#include "llvm/IR/PassManager.h"
#include "llvm/IR/Value.h"
#include "llvm/Transforms/IPO/AntiPIROP.h"

using namespace llvm;

static const std::string FunctionPrefix = "__trampoline_";
static const std::string SectionPrefix = ".tramp.indirect.";

struct DirectCallSiteVisitor : public InstVisitor<DirectCallSiteVisitor>
{
  private:
    SmallVector<Instruction*>& DirectCallSites;

  public:
    DirectCallSiteVisitor(SmallVector<Instruction*>& DCS) : DirectCallSites(DCS) {}

    void commonVisitor(CallBase& I) {
      if (!I.isInlineAsm() && !I.isIndirectCall()
          && !I.isDebugOrPseudoInst() && !I.isLifetimeStartOrEnd()) {
        DirectCallSites.push_back(&I);
      }

    }
    void visitCallInst(CallInst& I)
    {
      commonVisitor(I);
    }

    void visitInvokeInst(InvokeInst& I)
    {
      commonVisitor(I);
    }
};

class CheckpointBuilder
{
  protected:
    Type* RecordType;

  public:
    CheckpointBuilder(Module& M)
    {
      auto& Context = M.getContext();
      RecordType = Type::getInt32Ty(Context);
    }
    virtual ~CheckpointBuilder() {};
    virtual Instruction* insert(Instruction* InsertionPoint, const unsigned TrampolineID) = 0;
};

class NamedCheckpointBuilder : public CheckpointBuilder
{
  private:
    FunctionType* CPType;
    Function* CPFunc;

  public:
    NamedCheckpointBuilder(Module& M, StringRef CheckpointName)
      : CheckpointBuilder(M)
    {
      auto& Context = M.getContext();
      CPType = FunctionType::get(Type::getVoidTy(Context), {RecordType}, false);
      FunctionCallee F = M.getOrInsertFunction(CheckpointName, CPType);
      CPFunc = dyn_cast<Function>(F.getCallee());
    }

    Instruction* insert(Instruction* InsertionPoint, const unsigned TrampolineID) override {
      IRBuilder<> IRB(InsertionPoint);
      Value* Args[1] = {ConstantInt::get(RecordType, TrampolineID)};
      CallInst* C = IRB.CreateCall(CPType, CPFunc, Args);
      C->setTailCallKind(CallInst::TCK_NoTail);
      return C;
    }
};

class InlineCheckpointBuilder : public CheckpointBuilder
{
  protected:
    GlobalVariable* Record;

  public:
    InlineCheckpointBuilder(Module& M) : CheckpointBuilder(M)
  {
    Value* C = M.getOrInsertGlobal("mvee_record", RecordType, [&] {
        return new GlobalVariable(
            M, RecordType, /*isConstant=*/true, GlobalValue::WeakODRLinkage,
            ConstantInt::get(RecordType, 0), "mvee_record");
        });
    Record = dyn_cast<GlobalVariable>(C);
    Record->setThreadLocal(true);
    Record->setVisibility(GlobalValue::HiddenVisibility);
  }
};

class InlineXORCheckpointBuilder : public InlineCheckpointBuilder
{
  public:
    InlineXORCheckpointBuilder(Module& M) :
      InlineCheckpointBuilder(M) {}

    Instruction* insert(Instruction* InsertionPoint, const unsigned TrampolineID) override{
      IRBuilder<> IRB(InsertionPoint);
      Value* ID = ConstantInt::get(RecordType, TrampolineID);
      Value* Orig = IRB.CreateLoad(RecordType, Record);

      // XOR RECORD, ID
      Value* New = IRB.CreateXor(Orig, ID);

      IRB.CreateStore(New, Record);
      return InsertionPoint;
    }
};

class InlineRotXORCheckpointBuilder : public InlineCheckpointBuilder
{
  public:
    InlineRotXORCheckpointBuilder(Module& M) :
      InlineCheckpointBuilder(M) {}

    Instruction* insert(Instruction* InsertionPoint, const unsigned TrampolineID) override{
      IRBuilder<> IRB(InsertionPoint);
      Value* ID = ConstantInt::get(RecordType, TrampolineID);
      Value* Orig = IRB.CreateLoad(RecordType, Record);

      // ROTATE RECORD LEFT BY 1
      // XOR RECORD, ID
      Value* Rot = IRB.CreateIntrinsic(Intrinsic::fshl, {RecordType}, {Orig, Orig, ConstantInt::get(RecordType, 1)});
      Value* New = IRB.CreateXor(Rot, ID);

      IRB.CreateStore(New, Record);
      return InsertionPoint;
    }
};

// Create the Trampoline function for the Target Function. Aim to have it be
// optimized into a tail call to the Target Function.
static Function* createTrampoline(Module &M, Function *Target, unsigned TrampolineID, std::unique_ptr<CheckpointBuilder>& CB) {
  StringRef OrigName = Target->getName();

  // Use weak linkage when possible, and static (internal) when necessary. This 
  // avoids duplicates of the trampolines, there should only be one trampoline
  // per target function in the final binary.
  Function* Trampoline = Function::Create(Target->getFunctionType(),
      Target->hasInternalLinkage() ? GlobalValue::InternalLinkage : GlobalValue::WeakAnyLinkage, FunctionPrefix + OrigName, M);

  // Make sure the Target function is not inlined into the Trampoline
  Trampoline->setSection((SectionPrefix + OrigName).str());

  // Copy over alignment. By default this will be 1 (which we'd prefer), but
  // C++ member functions might require an alignment of 2.
  Trampoline->setAlignment(Target->getAlign());

  // Populate the function: we want it to be optimized into a tail call, so..
  // We use an entrypoint BB that simply calls the Target function with all
  // its arguments, and immediately returns its return value.
  BasicBlock* Entry = BasicBlock::Create(M.getContext(), "entry", Trampoline);
  IRBuilder<> IRB(Entry);

  // Pass along all the arguments, gather them using this vector..
  SmallVector<Value *, 8> Args;
  for (Argument &Arg: Trampoline->args())
    Args.push_back(&Arg);
  CallInst* RV = IRB.CreateCall(Target, Args);

  // Ensure a tail call
  RV->setTailCallKind(CallInst::TCK_MustTail);
  RV->setIsNoInline();

  if (CB)
    CB->insert(RV, TrampolineID);

  // Add return, either void or with Value
  if (Trampoline->getReturnType()->isVoidTy())
    IRB.CreateRetVoid();
  else
    IRB.CreateRet(RV);

  Trampoline->addFnAttr(Attribute::PiropTrampoline);

  return Trampoline;
}

static bool isIndirectUse(const Use& U) {
  const User *FU = U.getUser();
  const auto *Call = dyn_cast<CallBase>(FU);
  if (Call && Call->isCallee(&U))// Direct call
    return false;
  if (isa<BlockAddress>(FU))// blockaddress(@function, %block)
    return false;

  return true;
}

PreservedAnalyses AntiPIROPPass::run(Module &M, ModuleAnalysisManager &AM) {
  StringRef CheckpointName = M.getAntiPIROPCheckpointName();
  if (CheckpointName.empty() || CheckpointName == "base")
    return PreservedAnalyses::all();

  // Gather all direct callers
  SmallVector<Instruction*> DirectCallSites;
  if (CheckpointName != "only_trampolines_indirect")
  {
    DirectCallSiteVisitor V(DirectCallSites);
    V.visit(M);
  }

  // Gather all indirect targets
  SmallVector<Function *> IndirectTargets;
  if (CheckpointName != "only_trampolines_direct")
  {
    for (Function &F : M) {
      // Don't transform personalities
      if (classifyEHPersonality(&F) != EHPersonality::Unknown)
        continue;

      // Don't transform the _start function: when ld.so's _start is replaced with a trampoline,
      // they can't correctly identify anymore whether the binary is loaded as an interpreter
      // or as the main executable, and the wrong code path is taken.
      if (F.getName() == "_start")
        continue;

      for (const Use& U : F.uses()) {
        if (isIndirectUse(U)) {
          IndirectTargets.push_back(&F);
          break;
        }
      }
    }
  }

  // Early return if we have nothing to do
  if (IndirectTargets.empty() && DirectCallSites.empty())
    return PreservedAnalyses::all();

  std::unique_ptr<CheckpointBuilder> CB = nullptr;
  if (CheckpointName.startswith("inline")) {
    if (CheckpointName == "inline_xor")
      CB.reset(new InlineXORCheckpointBuilder(M));
    else if (CheckpointName == "inline_rotxor")
      CB.reset(new InlineRotXORCheckpointBuilder(M));
    else {
      errs() << "Unknown inline checkpoint method " << CheckpointName << "\n";
      return PreservedAnalyses::all();
    }
  }
  else if (!CheckpointName.startswith("only_trampolines")) {
    CB.reset(new NamedCheckpointBuilder(M, CheckpointName));
  }

  // Handle all direct calls: add any instrumentation required, then split off
  // the call instruction into its own BB. This split off BB will become the
  // trampoline.
  unsigned CallSiteID = 1;
  bool Split = true;
  for (auto *CI : DirectCallSites) {
    Instruction *RangeBegin = CI, *RangeEnd = CI;
    if (CB) {
      CallBase* I = dyn_cast<CallBase>(CI);
      uint32_t TrampolineID = hash_value(I->getFunction()->getName())
        ^ hash_value(CallSiteID++);
      RangeBegin = CB->insert(CI, TrampolineID);
    }

    if (Split) {
      // Split in three: a BB containing the call, one before, and one after
      BasicBlock* CallBB = CI->getParent();
      if (RangeBegin != CallBB->getFirstNonPHIOrDbgOrLifetime())
        CallBB = CallBB->splitBasicBlock(RangeBegin);
      if (!RangeEnd->isTerminator())
        CallBB->splitBasicBlock(RangeEnd->getNextNode());
    }
  }

  // Handle all indirect targets. We create a trampoline for every target, just
  // to be sure. Replace every indirect use by a use of the trampoline. If the
  // trampoline ends up not being used, it'll just be DCE'd.
  for (Function *T : IndirectTargets) {
    uint32_t TrampolineID = hash_value(T->getName()) ^ hash_value(CallSiteID++);
    auto* Trampoline = createTrampoline(M, T, TrampolineID, CB);
    T->replaceUsesWithIf(Trampoline, [](Use &U) { return isIndirectUse(U); });
  }

  // List all non-trampoline functions still left over that have their address taken
  for (const Function &F : M) {
    if (F.hasAddressTaken() && !F.getName().startswith(FunctionPrefix))
      errs() << " Post Address taken: " << F.getName() << "\n";
  }

  return PreservedAnalyses::none();
}
