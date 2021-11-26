#include "X86.h"
#include "X86InstrBuilder.h"
#include "X86InstrInfo.h"
#include "X86Subtarget.h"
#include "llvm/CodeGen/MachineBasicBlock.h"
#include "llvm/CodeGen/MachineFrameInfo.h"
#include "llvm/CodeGen/MachineFunction.h"
#include "llvm/CodeGen/MachineFunctionPass.h"
#include "llvm/CodeGen/MachineInstr.h"
#include "llvm/CodeGen/MachineInstrBuilder.h"
#include "llvm/CodeGen/MachineOperand.h"
#include "llvm/CodeGen/Passes.h"
#include "llvm/IR/DebugLoc.h"
#include "llvm/InitializePasses.h"
#include "llvm/Support/Debug.h"

using namespace llvm;
#define DEBUG_TYPE "x86-overwrite-return-address"

namespace {

class X86OverwriteReturnAddress : public MachineFunctionPass {
public:
  X86OverwriteReturnAddress() : MachineFunctionPass(ID) {}

  StringRef getPassName() const override {
    return "X86 Overwrite Return Address";
  }
  void getAnalysisUsage(AnalysisUsage &AU) const override;
  bool runOnMachineFunction(MachineFunction &MF) override;

  static char ID;
};

char X86OverwriteReturnAddress::ID = 0;

} // namespace

INITIALIZE_PASS_BEGIN(X86OverwriteReturnAddress, DEBUG_TYPE,
                      "X86 Overwrite Return Address", false, false)
INITIALIZE_PASS_END(X86OverwriteReturnAddress, DEBUG_TYPE,
                    "X86 Overwrite Return Address", false, false)

void X86OverwriteReturnAddress::getAnalysisUsage(AnalysisUsage &AU) const {
  AU.setPreservesAll();
  MachineFunctionPass::getAnalysisUsage(AU);
}

FunctionPass *llvm::createX86OverwriteReturnAddressPass() {
  return new X86OverwriteReturnAddress();
}

bool X86OverwriteReturnAddress::runOnMachineFunction(MachineFunction &MF) {
  const X86Subtarget &ST = MF.getSubtarget<X86Subtarget>();
  const X86InstrInfo *TII = ST.getInstrInfo();
  const X86RegisterInfo *TRI = ST.getRegisterInfo();
  const bool Is64Bit = ST.is64Bit();
  bool Changed = false;

  for (MachineBasicBlock &MBB : MF) {
    for (MachineBasicBlock::iterator MII = MBB.begin(), MIE = MBB.end();
         MII != MIE;) {
      MachineInstr &MI = *MII++;

      // For calls (except for tail calls!)
      if (MI.isCall() && !MI.isReturn())
      {
        if (Is64Bit)
        {
          //addRegOffset(BuildMI(MBB, MII, MI.getDebugLoc(), TII->get(X86::MOV64mi32)), TRI->getStackRegister(), true, -8)
          //.addImm(0);
          addRegOffset(BuildMI(MBB, MII, MI.getDebugLoc(), TII->get(X86::MOV64mr)), TRI->getStackRegister(), true, -8)
            .addReg(TRI->getStackRegister());
        }
        else
          addRegOffset(BuildMI(MBB, MII, MI.getDebugLoc(), TII->get(X86::MOV64mi32)), TRI->getStackRegister(), true, -4)
            .addImm(0);

        Changed = true;
      }
    }
  }

  return Changed;
}
