//===-- PIROPTrampolineSplitter.cpp - Split PIROP trampolines to their own
//section //---------------------------------------------------------------===//
//
// Part of the LLVM Project, under the Apache License v2.0 with LLVM Exceptions.
// See https://llvm.org/LICENSE.txt for license information.
// SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception
//
//===----------------------------------------------------------------------===//
//
// \file
// Uses profile information to split out cold blocks.
//
// This pass splits out cold machine basic blocks from the parent function. This
// implementation leverages the basic block section framework. Blocks marked
// cold by this pass are grouped together in a separate section prefixed with
// ".text.unlikely.*". The linker can then group these together as a cold
// section. The split part of the function is a contiguous region identified by
// the symbol "foo.cold". Grouping all cold blocks across functions together
// decreases fragmentation and improves icache and itlb utilization. Note that
// the overall changes to the binary size are negligible; only a small number of
// additional jump instructions may be introduced.
//
// For the original RFC of this pass please see
// https://groups.google.com/d/msg/llvm-dev/RUegaMg-iqc/wFAVxa6fCgAJ
//===----------------------------------------------------------------------===//

#include "llvm/ADT/SmallVector.h"
#include "llvm/ADT/Statistic.h"
#include "llvm/CodeGen/BasicBlockSectionUtils.h"
#include "llvm/CodeGen/MachineBasicBlock.h"
#include "llvm/CodeGen/MachineFunction.h"
#include "llvm/CodeGen/MachineFunctionPass.h"
#include "llvm/CodeGen/MachineInstr.h"
#include "llvm/CodeGen/MachineModuleInfo.h"
#include "llvm/CodeGen/MachineOperand.h"
#include "llvm/CodeGen/Passes.h"
#include "llvm/CodeGen/TargetInstrInfo.h"
#include "llvm/IR/Function.h"
#include "llvm/IR/InstrTypes.h"
#include "llvm/IR/Instructions.h"
#include "llvm/IR/Module.h"
#include "llvm/InitializePasses.h"
#include "llvm/Support/CommandLine.h"
#include "llvm/Target/TargetLoweringObjectFile.h"

using namespace llvm;

namespace {

class PIROPTrampolineSplitter : public MachineFunctionPass {
public:
  static char ID;
  PIROPTrampolineSplitter() : MachineFunctionPass(ID) {
    initializePIROPTrampolineSplitterPass(*PassRegistry::getPassRegistry());
  }

  StringRef getPassName() const override {
    return "PIROP Trampoline Splitter Transformation";
  }

  void getAnalysisUsage(AnalysisUsage &AU) const override;

  bool runOnMachineFunction(MachineFunction &F) override;
};
} // end anonymous namespace

bool PIROPTrampolineSplitter::runOnMachineFunction(MachineFunction &MF) {
  StringRef CheckpointName = MF.getFunction().getParent()->getAntiPIROPCheckpointName();
  if (CheckpointName.empty() || CheckpointName == "base" || CheckpointName == "only_trampolines_indirect")
    return false;

  // Gather all direct call sites
  const TargetInstrInfo *TII = MF.getSubtarget().getInstrInfo();
  SmallVector<MachineInstr*> DirectCallSites;
  for (auto &MBB : MF) {
    for (auto &I : MBB) {
      if (I.isCall()) {
        const MachineOperand &MO = TII->getCalleeOperand(I);
        if (!MO.isReg() && !(MO.isGlobal() && (MO.getGlobal()->getName() == CheckpointName)))
          DirectCallSites.push_back(&I);
      }
    }
  }

  // Early return
  if (DirectCallSites.empty())
    return false;

  // Gather all trampoline BBs that should be placed in their own section
  // Split these BBs up so that they only contain the relevant calls
  SmallVector<MachineBasicBlock*> Trampolines;
  for (auto *CI : DirectCallSites)
  {
    MachineBasicBlock* OrigBB = CI->getParent();
    MachineBasicBlock* TrampolineBB = OrigBB;

    bool Split = true;
    if (Split) {
      auto First = OrigBB->getFirstNonDebugInstr();
      auto Last = OrigBB->getFirstTerminator();

      // Include EH_LABELs in the range before and afer the invoke
      MachineInstr *RangeBegin = CI, *RangeEnd = CI;

      auto It = RangeEnd->getIterator();
      if (std::next(It) != OrigBB->end() && (std::next(std::next(It)) == OrigBB->end())&& std::next(It)->isEHLabel())
      {
        RangeEnd = &*std::next(It);

        // Search back for EH_LABEL
        It = RangeBegin->getIterator();
        while((std::prev(It) != OrigBB->begin()) && !std::prev(It)->isEHLabel())
          It = std::prev(It);

        RangeBegin = &*std::prev(It);
        if (!RangeBegin->isEHLabel())
          outs() << *OrigBB;
        assert(RangeBegin->isEHLabel() && "Well fuck!");
      }

      if (RangeBegin != First)
        TrampolineBB = OrigBB->splitAt(*RangeBegin->getPrevNode());
      else
        TrampolineBB = OrigBB;

      if (RangeEnd->getNextNode() != Last)
        TrampolineBB->splitAt(*RangeEnd);
    }

    if (!TrampolineBB->isEHPad())
      Trampolines.push_back(TrampolineBB);
  }

  // Renumbering blocks here preserves the order of the blocks as
  // sortBasicBlocksAndUpdateBranches uses the numeric identifier to sort
  // blocks. Preserving the order of blocks is essential to retaining decisions
  // made by prior passes such as MachineBlockPlacement.
  MF.RenumberBlocks();
  MF.setBBSectionsType(BasicBlockSection::Preset);

  // Assign every trampoline to its own section
  for (auto *TrampolineBB : Trampolines) {
    TrampolineBB->setSectionID({static_cast<unsigned int>(TrampolineBB->getNumber())});
    TrampolineBB->setIsTrampoline();
  }

  auto Comparator = [](const MachineBasicBlock &X, const MachineBasicBlock &Y) {
    return X.getSectionID().Number < Y.getSectionID().Number;
  };
  sortBasicBlocksAndUpdateBranches(MF, Comparator);

  return true;
}

void PIROPTrampolineSplitter::getAnalysisUsage(AnalysisUsage &AU) const {
  AU.addRequired<MachineModuleInfoWrapperPass>();
}

char PIROPTrampolineSplitter::ID = 0;
INITIALIZE_PASS(PIROPTrampolineSplitter, "pirop-trampoline-split",
                "Split PIROP trampolines into their own basic blocks", false,
                false)

MachineFunctionPass *llvm::createPIROPTrampolineSplitterPass() {
  return new PIROPTrampolineSplitter();
}
