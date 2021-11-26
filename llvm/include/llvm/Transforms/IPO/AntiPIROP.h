#ifndef LLVM_TRANSFORMS_ANTI_PIROP_H
#define LLVM_TRANSFORMS_ANTI_PIROP_H

#include "llvm/IR/PassManager.h"

namespace llvm {

class AntiPIROPPass : public PassInfoMixin<AntiPIROPPass> {
public:
  PreservedAnalyses run(Module &M, ModuleAnalysisManager &AM);
};

} // namespace llvm

#endif // LLVM_TRANSFORMS_ANTI_PIROP_H
