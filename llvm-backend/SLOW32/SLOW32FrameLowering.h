#ifndef LLVM_LIB_TARGET_SLOW32_SLOW32FRAMELOWERING_H
#define LLVM_LIB_TARGET_SLOW32_SLOW32FRAMELOWERING_H

#include "llvm/CodeGen/MachineFrameInfo.h"
#include "llvm/CodeGen/TargetFrameLowering.h"

namespace llvm {

class RegScavenger;

class SLOW32FrameLowering : public TargetFrameLowering {
public:
  SLOW32FrameLowering()
      : TargetFrameLowering(StackGrowsDown, Align(4), 0, Align(4)) {}

  void emitPrologue(MachineFunction &MF, MachineBasicBlock &MBB) const override;
  void emitEpilogue(MachineFunction &MF, MachineBasicBlock &MBB) const override;

  bool hasFPImpl(const MachineFunction &MF) const override;

  /// Shrink-wrapping: the prologue and epilogue go where ShrinkWrap puts
  /// them, so an early exit that needs no frame pays for none.  Not for a
  /// function that uses r31 other than through calls and returns -- r31 is
  /// not in the callee-saved list, so ShrinkWrap could not see such a use
  /// and could save LR after it.  CFI: CFIFixup (on whenever there are
  /// frame moves) repairs the layout, with resetCFIToInitialState below.
  bool enableShrinkWrapping(const MachineFunction &MF) const override;

  void resetCFIToInitialState(MachineBasicBlock &MBB) const override;

  /// Always materialise call frames with ADJCALLSTACK* so outgoing stack
  /// arguments sit below the fixed LR/FP save slots at SP+0/+4.
  bool hasReservedCallFrame(const MachineFunction &MF) const override {
    return false;
  }

  /// PEI's replaceFrameIndices is the walk that turns ADJCALLSTACK* into
  /// the SP adjustments hasReservedCallFrame()=false relies on. Its default
  /// gate is hasStackObjects(), and the fixed LR/FP saves are not frame
  /// objects, so a function with no locals whose call passes arguments on
  /// the stack never got the walk: the pseudos were dropped silently and
  /// the outgoing argument was stored at SP+0, over the saved LR.
  /// sqlite3_create_function forwarding its eight arguments plus a ninth to
  /// sqlite3_create_function_v2 returned to address 0 (2026-09-06).
  bool needsFrameIndexResolution(const MachineFunction &MF) const override {
    const MachineFrameInfo &MFI = MF.getFrameInfo();
    return MFI.hasStackObjects() || MFI.adjustsStack();
  }

  /// The base-class answer, hasReservedCallFrame || hasFP, but false for a
  /// realigned frame: it has FP, yet addresses its locals from SP, so the
  /// SPAdj walk must see the pseudos (the note below).  Without this a
  /// local's address taken between ADJCALLSTACKDOWN and the call came out
  /// low by the outgoing-argument size: libc++'s map insertion in a
  /// realigned main read the tree through a pointer to the wrong slot.
  bool canSimplifyCallFramePseudos(const MachineFunction &MF) const override {
    return hasFP(MF) && !isRealigned(MF);
  }

  // NOTE: why it is not simply true.
  // An earlier override forced it to true (to stop ADJCALLSTACK pseudos
  // leaking into the asm printer as comments in leaf callers), but
  // "true" lets PEI eliminate the pseudos BEFORE replaceFrameIndices
  // walks the function — SPAdj tracking never sees them, so every
  // SP-relative frame index inside a call-argument region resolved
  // with SPAdj=0 and eliminateFrameIndex's `Offset += SPAdj` fix was
  // dead code. In frameless functions (the -O1+ default since the
  // frame-pointer-omission change) a local's address materialized
  // between ADJCALLSTACKDOWN and the call came out low by the
  // outgoing-argument size: rogue's status_line snprintf wrote
  // "Level: 1..." 32 bytes low, straight over the saved LR at sp+0,
  // and the function returned into string bytes (PC=0x31203a6c =
  // "l: 1"). The base-class default (hasReservedCallFrame || hasFP)
  // keeps the pseudos for PEI's SPAdj-tracked walk, which both
  // eliminates them (no printer leak) and passes the adjustment down.

  /// Bytes for fixed LR/FP saves the prologue places at the bottom of the
  /// frame (not counted in MachineFrameInfo::getStackSize()).
  unsigned getPrologueSaveSize(const MachineFunction &MF) const;

  /// True when the function must preserve LR across its body: calls, FP
  /// setup, or (post-RA) the allocator having used r31 as a scratch.
  bool needsLRSave(const MachineFunction &MF) const;

  /// True when the prologue must save r30: either it serves as the frame
  /// pointer, or (post-RA) the allocator used it as a scratch and the
  /// caller may rely on it being preserved (r30 is in the CSR regmask).
  bool needsFPSave(const MachineFunction &MF) const;

  /// Full SP adjustment the prologue performs: locals + fixed saves,
  /// rounded up to the 4-byte stack alignment the datalayout advertises.
  uint64_t getAlignedFrameSize(const MachineFunction &MF) const;

  /// A frame realigned for a local aligned past the stack's 16 bytes
  /// (`_Alignas(64)`).  Its layout, from the incoming SP (= FP) down:
  ///   the fixed objects below the incoming SP (the varargs save area),
  ///   FP-Top+4 : old FP,  FP-Top : LR,
  ///   the callee-saved spill slots, 8 bytes below PEI's offsets,
  ///   padding to a multiple of the alignment, B,
  ///   the locals at B + their offset, down to SP = B - getRealignLocalSize.
  /// Fixed objects and spill slots are FP-relative, locals SP-relative.
  bool isRealigned(const MachineFunction &MF) const;
  uint64_t getRealignTop(const MachineFunction &MF) const;
  uint64_t getRealignLocalSize(const MachineFunction &MF) const;
  void emitRealignSP(MachineBasicBlock &MBB, MachineBasicBlock::iterator I,
                     const DebugLoc &DL, bool FromFP,
                     MachineInstr::MIFlag Flag) const;

  /// Fixes the LR/FP save decisions (see SLOW32MachineFunctionInfo) and
  /// keeps r30/r31 out of the generic CSR spill machinery — the fixed
  /// prologue saves them itself.
  void determineCalleeSaves(MachineFunction &MF, BitVector &SavedRegs,
                            RegScavenger *RS) const override;

  StackOffset getFrameIndexReference(const MachineFunction &MF, int FI,
                                     Register &FrameReg) const override;

  MachineBasicBlock::iterator
  eliminateCallFramePseudoInstr(MachineFunction &MF, MachineBasicBlock &MBB,
                                MachineBasicBlock::iterator I) const override;

  void processFunctionBeforeFrameFinalized(
      MachineFunction &MF, RegScavenger *RS = nullptr) const override;
};

} // namespace llvm

#endif
