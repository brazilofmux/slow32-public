#ifndef LLVM_LIB_TARGET_SLOW32_SLOW32ISELLOWERING_H
#define LLVM_LIB_TARGET_SLOW32_SLOW32ISELLOWERING_H

#include "SLOW32.h"
#include "llvm/CodeGen/CallingConvLower.h"
#include "llvm/CodeGen/TargetLowering.h"
#include "llvm/IR/RuntimeLibcalls.h"

namespace llvm {
namespace SLOW32ISD {
enum NodeType {
  FIRST_NUMBER = ISD::BUILTIN_OP_END,
  RET_FLAG,
  BR_CC,  // Conditional branch (BEQ)
  BR_NE,  // Branch not equal (BNE)
  BR_LT,  // Signed less-than
  BR_GE,  // Signed greater-or-equal
  BR_GT,  // Signed greater-than
  BR_LE,  // Signed less-or-equal
  BR_LTU, // Unsigned less-than
  BR_GEU, // Unsigned greater-or-equal
  BR_GTU, // Unsigned greater-than
  BR_LEU, // Unsigned less-or-equal
  CALL,   // Function call
  TAIL,   // Tail call: the frame is popped, then a jump to the callee
  HI,     // High 20 bits of an address
  LO,     // Low 12 bits of an address
  BuildPairF64,  // Combine two i32 into one f64 (via stack)
  SplitF64,      // Split one f64 into two i32 (via stack)
  FCVT_L,        // signed fp → i64 (as f64 GPRPair): takes f32/f64, produces f64
  FCVT_LU,       // unsigned fp → i64 (as f64 GPRPair)
  FCVT_FROM_L,   // signed i64 (as f64 GPRPair) → fp: takes f64, produces f32/f64
  FCVT_FROM_LU   // unsigned i64 (as f64 GPRPair) → fp
};
}
class SLOW32TargetLowering : public TargetLowering {
public:
  SLOW32TargetLowering(const TargetMachine &TM);

  const char *getTargetNodeName(unsigned Opcode) const override;

  // SLOW-32 is single-hart: no interrupts, no threads. Control leaves the
  // guest only via a voluntary YIELD to the host emulator, so a plain
  // load/store IS atomic with respect to every observer. Lower all atomic
  // operations to their non-atomic equivalents. Revisit if the ISA ever
  // gains preemptive interrupts or true multi-hart shared memory.
  AtomicExpansionKind shouldExpandAtomicLoadInIR(const LoadInst *LI) const override {
    return AtomicExpansionKind::NotAtomic;
  }
  AtomicExpansionKind shouldExpandAtomicStoreInIR(const StoreInst *SI) const override {
    return AtomicExpansionKind::NotAtomic;
  }
  AtomicExpansionKind
  shouldExpandAtomicRMWInIR(const AtomicRMWInst *RMW) const override {
    return AtomicExpansionKind::NotAtomic;
  }
  AtomicExpansionKind
  shouldExpandAtomicCmpXchgInIR(const AtomicCmpXchgInst *AI) const override {
    return AtomicExpansionKind::NotAtomic;
  }

  SDValue LowerOperation(SDValue Op, SelectionDAG &DAG) const override;
  SDValue LowerGlobalAddress(SDValue Op, SelectionDAG &DAG) const;
  SDValue LowerExternalSymbol(SDValue Op, SelectionDAG &DAG) const;
  SDValue LowerJumpTable(SDValue Op, SelectionDAG &DAG) const;
  SDValue LowerConstantPool(SDValue Op, SelectionDAG &DAG) const;
  SDValue LowerBlockAddress(SDValue Op, SelectionDAG &DAG) const;
  SDValue LowerFRAMEADDR(SDValue Op, SelectionDAG &DAG) const;
  SDValue LowerRETURNADDR(SDValue Op, SelectionDAG &DAG) const;
  SDValue LowerVASTART(SDValue Op, SelectionDAG &DAG) const;
  SDValue LowerVAARG(SDValue Op, SelectionDAG &DAG) const;
  SDValue LowerBRCOND(SDValue Op, SelectionDAG &DAG) const;
  SDValue LowerBR_CC(SDValue Op, SelectionDAG &DAG) const;
  SDValue LowerSELECT(SDValue Op, SelectionDAG &DAG) const;
  SDValue LowerFCOPYSIGN(SDValue Op, SelectionDAG &DAG) const;
  SDValue LowerLOAD(SDValue Op, SelectionDAG &DAG) const;
  SDValue LowerSTORE(SDValue Op, SelectionDAG &DAG) const;
  SDValue LowerSHL_PARTS(SDValue Op, SelectionDAG &DAG) const;
  SDValue LowerSRL_PARTS(SDValue Op, SelectionDAG &DAG) const;
  SDValue LowerSRA_PARTS(SDValue Op, SelectionDAG &DAG) const;
  SDValue LowerUADDO       (SDValue Op, SelectionDAG &DAG) const;
  SDValue LowerUADDO_CARRY (SDValue Op, SelectionDAG &DAG) const;
  SDValue LowerUSUBO       (SDValue Op, SelectionDAG &DAG) const;
  SDValue LowerUSUBO_CARRY (SDValue Op, SelectionDAG &DAG) const;
  SDValue LowerUMUL_LOHI   (SDValue Op, SelectionDAG &DAG) const;
  SDValue LowerSMUL_LOHI   (SDValue Op, SelectionDAG &DAG) const;
  SDValue LowerUDIV        (SDValue Op, SelectionDAG &DAG) const;
  SDValue LowerUREM        (SDValue Op, SelectionDAG &DAG) const;

  SDValue LowerFormalArguments(SDValue Chain, CallingConv::ID CallConv,
                               bool isVarArg,
                               const SmallVectorImpl<ISD::InputArg> &Ins,
                               const SDLoc &dl, SelectionDAG &DAG,
                               SmallVectorImpl<SDValue> &InVals) const override;

  bool CanLowerReturn(CallingConv::ID CallConv, MachineFunction &MF,
                      bool isVarArg,
                      const SmallVectorImpl<ISD::OutputArg> &Outs,
                      LLVMContext &Context, const Type *RetTy) const override;

  SDValue LowerReturn(SDValue Chain, CallingConv::ID CallConv, bool isVarArg,
                     const SmallVectorImpl<ISD::OutputArg> &Outs,
                     const SmallVectorImpl<SDValue> &OutVals,
                     const SDLoc &dl, SelectionDAG &DAG) const override;

  SDValue LowerCall(TargetLowering::CallLoweringInfo &CLI,
                   SmallVectorImpl<SDValue> &InVals) const override;

  // A call in tail position that the middle end marked `tail` may be a
  // jump; isEligibleForTailCallOptimization says which ones are.
  bool mayBeEmittedAsTailCall(const CallInst *CI) const override;
  bool isEligibleForTailCallOptimization(
      CCState &CCInfo, CallLoweringInfo &CLI, MachineFunction &MF,
      const SmallVectorImpl<CCValAssign> &ArgLocs) const;

  // Memory operation optimizations
  EVT getOptimalMemOpType(LLVMContext &Context, const MemOp &Op,
                          const AttributeList &FuncAttributes) const override;

  // Tell LLVM about misaligned memory access support
  bool allowsMisalignedMemoryAccesses(EVT VT, unsigned AddrSpace,
                                      Align Alignment,
                                      MachineMemOperand::Flags Flags = MachineMemOperand::MONone,
                                      unsigned *Fast = nullptr) const override;


  // Addressing mode queries
  bool isLegalAddressingMode(const DataLayout &DL, const AddrMode &AM,
                             Type *Ty, unsigned AS,
                             Instruction *I = nullptr) const override;

  // Custom instruction expansion
  MachineBasicBlock *EmitInstrWithCustomInserter(MachineInstr &MI,
                                                 MachineBasicBlock *BB) const override;

  // Replace custom node results for type legalization
  void ReplaceNodeResults(SDNode *N, SmallVectorImpl<SDValue> &Results,
                          SelectionDAG &DAG) const override;

  // Inline assembly support
  ConstraintType getConstraintType(StringRef Constraint) const override;
  
  std::pair<unsigned, const TargetRegisterClass *>
  getRegForInlineAsmConstraint(const TargetRegisterInfo *TRI,
                               StringRef Constraint, MVT VT) const override;
  
  void LowerAsmOperandForConstraint(SDValue Op, StringRef Constraint,
                                    std::vector<SDValue> &Ops,
                                    SelectionDAG &DAG) const override;
  
  // Exception handling registers
  Register
  getExceptionPointerRegister(ExceptionHandling EH,
                              const Constant *PersonalityFn) const override {
    return SLOW32::R3;
  }
  Register
  getExceptionSelectorRegister(ExceptionHandling EH,
                               const Constant *PersonalityFn) const override {
    return SLOW32::R4;
  }

  // Custom DAG combines
  SDValue PerformDAGCombine(SDNode *N, DAGCombinerInfo &DCI) const override;
  
private:
  // Helper functions for DAG combines
  SDValue performADDCombine(SDNode *N, DAGCombinerInfo &DCI) const;
  SDValue performMULCombine(SDNode *N, DAGCombinerInfo &DCI) const;
  SDValue performANDCombine(SDNode *N, DAGCombinerInfo &DCI) const;
  SDValue performORCombine(SDNode *N, DAGCombinerInfo &DCI) const;
  SDValue performSHLCombine(SDNode *N, DAGCombinerInfo &DCI) const;
};
}
#endif
