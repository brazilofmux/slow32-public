//===-- SLOW32FrameLowering.cpp - SLOW32 Frame Information ---------------===//

#include "SLOW32FrameLowering.h"
#include "SLOW32.h"
#include "SLOW32InstrInfo.h"
#include "SLOW32MachineFunctionInfo.h"
#include "SLOW32RegisterInfo.h"
#include "SLOW32Subtarget.h"
#include "llvm/ADT/SmallPtrSet.h"
#include "llvm/CodeGen/CFIInstBuilder.h"
#include "llvm/CodeGen/MachineFrameInfo.h"
#include "llvm/CodeGen/MachineFunction.h"
#include "llvm/CodeGen/MachineInstrBuilder.h"
#include "llvm/CodeGen/MachineRegisterInfo.h"
#include "llvm/CodeGen/RegisterScavenging.h"
#include "llvm/CodeGen/TargetRegisterInfo.h"
#include "llvm/IR/DiagnosticInfo.h"
#include "llvm/IR/Function.h"
#include <algorithm>
#include <cassert>

using namespace llvm;

namespace {

static const Register StackPtr = SLOW32::R29;
static const Register FramePtr = SLOW32::R30;
static const Register LinkReg = SLOW32::R31;

static bool needsDwarfCFI(const MachineFunction &MF) {
  return MF.needsFrameMoves();
}

static void emitAddImmediateChain(
    MachineBasicBlock &MBB, MachineBasicBlock::iterator InsertPt,
    const DebugLoc &DL, const SLOW32InstrInfo &TII, Register DestReg,
    Register SrcReg, int64_t Amount,
    MachineInstr::MIFlag Flag = MachineInstr::NoFlags) {
  TII.emitStagedAddImmediate(MBB, InsertPt, DL, DestReg, SrcReg, Amount,
                             /*StopWhenImmLegal=*/false, Flag);
}

} // end anonymous namespace

bool SLOW32FrameLowering::hasFPImpl(const MachineFunction &MF) const {
  const MachineFrameInfo &MFI = MF.getFrameInfo();
  const TargetRegisterInfo *RegInfo = MF.getSubtarget().getRegisterInfo();

  // Need a stable frame pointer when SP moves, the frame is realigned, the
  // address of the frame is taken, or the user disabled FP elimination.
  return MF.disableFramePointerElim() ||
         RegInfo->hasStackRealignment(MF) || MFI.hasVarSizedObjects() ||
         MFI.isFrameAddressTaken() || MFI.hasStackMap() ||
         MFI.hasPatchPoint();
}

bool SLOW32FrameLowering::enableShrinkWrapping(
    const MachineFunction &MF) const {
  if (MF.getFunction().hasOptNone())
    return false;
  for (const MachineBasicBlock &MBB : MF)
    for (const MachineInstr &MI : MBB) {
      if (MI.isCall() || MI.isReturn())
        continue;
      for (const MachineOperand &MO : MI.operands())
        if (MO.isReg() && MO.getReg() == LinkReg)
          return false;
    }
  return true;
}

// The fixed saves of r31 (and r30) are outside PEI's callee-saved list, so
// PEI's own liveness update does not cover them: when ShrinkWrap moved the
// prologue off the entry block, they are live from the entry to the save
// point and after the restore point.  The same region PEI computes
// (PrologEpilogInserter.cpp, updateLiveness).
static void addFixedSaveLiveIns(MachineFunction &MF, bool SaveFP) {
  MachineFrameInfo &MFI = MF.getFrameInfo();
  MachineBasicBlock *Entry = &MF.front();
  MachineBasicBlock *Save = MFI.getSavePoints().empty()
                                ? Entry
                                : MFI.getSavePoints().begin()->first;
  MachineBasicBlock *Restore = MFI.getRestorePoints().empty()
                                   ? nullptr
                                   : MFI.getRestorePoints().begin()->first;
  SmallPtrSet<MachineBasicBlock *, 8> Visited;
  SmallVector<MachineBasicBlock *, 8> WorkList;
  if (Entry != Save) {
    WorkList.push_back(Entry);
    Visited.insert(Entry);
  }
  Visited.insert(Save);
  if (Restore)
    WorkList.push_back(Restore);
  while (!WorkList.empty()) {
    MachineBasicBlock *Cur = WorkList.pop_back_val();
    if (Cur == Save && Save != Restore)
      continue;
    for (MachineBasicBlock *Succ : Cur->successors())
      if (Visited.insert(Succ).second)
        WorkList.push_back(Succ);
  }
  const MachineRegisterInfo &MRI = MF.getRegInfo();
  for (MachineBasicBlock *MBB : Visited) {
    if (!MBB->isLiveIn(LinkReg))
      MBB->addLiveIn(LinkReg);
    if (SaveFP && !MRI.isReserved(FramePtr) && !MBB->isLiveIn(FramePtr))
      MBB->addLiveIn(FramePtr);
  }
}

bool SLOW32FrameLowering::needsLRSave(const MachineFunction &MF) const {
  // Post-RA the decision is fixed by determineCalleeSaves; before that,
  // fall back to the conservative structural answer.
  if (auto Cached = MF.getInfo<SLOW32MachineFunctionInfo>()->isLRSaved())
    return *Cached;
  const MachineFrameInfo &MFI = MF.getFrameInfo();
  // Calls clobber LR. FRAMEADDR/RETURNADDR and FP setup also require it.
  return MFI.adjustsStack() || MFI.hasCalls() || MFI.isReturnAddressTaken() ||
         hasFP(MF);
}

bool SLOW32FrameLowering::needsFPSave(const MachineFunction &MF) const {
  if (auto Cached = MF.getInfo<SLOW32MachineFunctionInfo>()->isFPSaved())
    return *Cached;
  return hasFP(MF);
}

unsigned
SLOW32FrameLowering::getPrologueSaveSize(const MachineFunction &MF) const {
  unsigned Size = 0;
  if (needsLRSave(MF))
    Size += 4;
  if (needsFPSave(MF))
    Size += 4;
  return Size;
}

uint64_t
SLOW32FrameLowering::getAlignedFrameSize(const MachineFunction &MF) const {
  const MachineFrameInfo &MFI = MF.getFrameInfo();
  // The datalayout advertises S32: SP stays 4-byte aligned, which is all
  // the other compilers keep (stage08 cc, f77, PL/I, ...), so it is all a
  // function may assume of the SP it is called with.  It was S128 until
  // 2026-12-13, and a clang function called from their code took a
  // `_Alignas(16)` local to be aligned that was not.
  return alignTo(MFI.getStackSize() + getPrologueSaveSize(MF),
                 getStackAlign().value());
}

bool SLOW32FrameLowering::isRealigned(const MachineFunction &MF) const {
  return MF.getSubtarget().getRegisterInfo()->hasStackRealignment(MF);
}

// The LR/FP saves go below the fixed objects that sit below the incoming SP
// -- the varargs register save area, written FP-relative by the body.
uint64_t SLOW32FrameLowering::getRealignTop(const MachineFunction &MF) const {
  const MachineFrameInfo &MFI = MF.getFrameInfo();
  int64_t Below = 0;
  for (int FI = MFI.getObjectIndexBegin(); FI < 0; ++FI)
    if (!MFI.isDeadObjectIndex(FI))
      Below = std::min(Below, MFI.getObjectOffset(FI));
  return static_cast<uint64_t>(-Below) + 8;
}

static Align getRealignment(const MachineFunction &MF, Align StackAlign) {
  return std::max(MF.getFrameInfo().getMaxAlign(), StackAlign);
}

uint64_t
SLOW32FrameLowering::getRealignLocalSize(const MachineFunction &MF) const {
  return alignTo(MF.getFrameInfo().getStackSize(),
                 getRealignment(MF, getStackAlign()).value());
}

// SP = ((FP - Top) rounded down to the alignment) - LocalSize; FromFP
// false when SP already equals FP - Top.  Shifts, not an AND: no
// register to hold the mask is free in a landing pad (r1/r2 carry the
// exception) or at a shrink-wrapped prologue.
void SLOW32FrameLowering::emitRealignSP(MachineBasicBlock &MBB,
                                        MachineBasicBlock::iterator I,
                                        const DebugLoc &DL, bool FromFP,
                                        MachineInstr::MIFlag Flag) const {
  MachineFunction &MF = *MBB.getParent();
  const SLOW32InstrInfo &TII =
      *static_cast<const SLOW32InstrInfo *>(MF.getSubtarget().getInstrInfo());
  const unsigned Shift = Log2(getRealignment(MF, getStackAlign()));
  if (FromFP)
    emitAddImmediateChain(MBB, I, DL, TII, StackPtr, FramePtr,
                          -static_cast<int64_t>(getRealignTop(MF)), Flag);
  BuildMI(MBB, I, DL, TII.get(SLOW32::SRLI), StackPtr)
      .addReg(StackPtr)
      .addImm(Shift)
      .setMIFlag(Flag);
  BuildMI(MBB, I, DL, TII.get(SLOW32::SLLI), StackPtr)
      .addReg(StackPtr)
      .addImm(Shift)
      .setMIFlag(Flag);
  emitAddImmediateChain(MBB, I, DL, TII, StackPtr, StackPtr,
                        -static_cast<int64_t>(getRealignLocalSize(MF)), Flag);
}

void SLOW32FrameLowering::determineCalleeSaves(MachineFunction &MF,
                                               BitVector &SavedRegs,
                                               RegScavenger *RS) const {
  TargetFrameLowering::determineCalleeSaves(MF, SavedRegs, RS);

  // The fixed prologue saves r30/r31 at SP+0/+4 itself; PEI must not
  // allocate a second CSR spill slot for them.
  SavedRegs.reset(SLOW32::R30);
  SavedRegs.reset(SLOW32::R31);

  // Fix the save decisions now that register allocation is complete. Both
  // registers are allocatable in leaves (r30 only when !hasFP), so the
  // structural triggers alone are not enough: if the allocator used one as
  // a scratch, it must be saved too — r31 still holds the return address
  // at the return, and r30 is call-preserved from the caller's point of
  // view (it is in the CSR regmask).
  auto *FI = MF.getInfo<SLOW32MachineFunctionInfo>();
  const MachineFrameInfo &MFI = MF.getFrameInfo();
  const MachineRegisterInfo &MRI = MF.getRegInfo();
  FI->setLRSaved(MFI.adjustsStack() || MFI.hasCalls() ||
                 MFI.isReturnAddressTaken() || hasFP(MF) ||
                 MRI.isPhysRegModified(SLOW32::R31));
  FI->setFPSaved(hasFP(MF) || MRI.isPhysRegModified(SLOW32::R30));

  // A realigned frame addresses its locals from SP, which a dynamic alloca
  // moves; that would take a base pointer, which SLOW-32 does not have.
  // Say so rather than leave the object unaligned.
  if (MFI.hasVarSizedObjects() &&
      MFI.getMaxAlign() > getStackAlign())
    MF.getFunction().getContext().diagnose(DiagnosticInfoUnsupported(
        MF.getFunction(),
        "a local aligned past 16 bytes beside a variable-length array or "
        "alloca"));
}

StackOffset
SLOW32FrameLowering::getFrameIndexReference(const MachineFunction &MF, int FI,
                                            Register &FrameReg) const {
  const MachineFrameInfo &MFI = MF.getFrameInfo();
  const bool HasFP = hasFP(MF);

  FrameReg = HasFP ? FramePtr : StackPtr;

  if (isRealigned(MF)) {
    int64_t Off = MFI.getObjectOffset(FI) + MFI.getOffsetAdjustment();
    if (MFI.isFixedObjectIndex(FI))
      return StackOffset::getFixed(Off);
    for (const CalleeSavedInfo &CS : MFI.getCalleeSavedInfo())
      if (CS.getFrameIdx() == FI)
        return StackOffset::getFixed(Off - 8);
    FrameReg = StackPtr;
    return StackOffset::getFixed(Off +
                                 static_cast<int64_t>(getRealignLocalSize(MF)));
  }

  // ObjectOffset is relative to the incoming SP (where FP points after a
  // hasFP prologue). SP-relative addressing must add the full allocation so
  // far (PEI locals + fixed LR/FP slots at the bottom).
  int64_t Offset = MFI.getObjectOffset(FI) + MFI.getOffsetAdjustment();
  if (!HasFP)
    Offset += static_cast<int64_t>(getAlignedFrameSize(MF));

  return StackOffset::getFixed(Offset);
}

void SLOW32FrameLowering::emitPrologue(MachineFunction &MF,
                                       MachineBasicBlock &MBB) const {
  const SLOW32InstrInfo *TII =
      static_cast<const SLOW32InstrInfo *>(MF.getSubtarget().getInstrInfo());

  MachineBasicBlock::iterator MBBI = MBB.begin();
  DebugLoc DL;

  assert(SLOW32::GPRRegClass.contains(StackPtr) && "SP not in GPR");
  assert(SLOW32::GPRRegClass.contains(FramePtr) && "FP not in GPR");
  assert(SLOW32::GPRRegClass.contains(LinkReg) && "LR not in GPR");

  const bool HasFP = hasFP(MF);
  const bool SaveLR = needsLRSave(MF);
  const bool SaveFP = needsFPSave(MF);
  // A realigned frame first takes only the saves (and what is above them),
  // then realigns SP for the rest.
  const bool Realign = isRealigned(MF);
  const uint64_t FrameSize =
      Realign ? getRealignTop(MF) : getAlignedFrameSize(MF);
  assert((!Realign || (HasFP && SaveLR && SaveFP)) &&
         "a realigned frame saves LR and FP");

  if (FrameSize == 0)
    return;

  // Mark reserved regs live into the entry block.
  if (&MBB == &MF.front()) {
    MachineRegisterInfo &MRI = MF.getRegInfo();
    for (Register R : {StackPtr, LinkReg}) {
      if (!MRI.isLiveIn(R))
        MRI.addLiveIn(R);
      if (!MBB.isLiveIn(R))
        MBB.addLiveIn(R);
    }
    if (SaveFP) {
      if (!MRI.isLiveIn(FramePtr))
        MRI.addLiveIn(FramePtr);
      if (!MBB.isLiveIn(FramePtr))
        MBB.addLiveIn(FramePtr);
    }
  } else {
    addFixedSaveLiveIns(MF, SaveFP);
  }

  // sp = sp - FrameSize
  emitAddImmediateChain(MBB, MBBI, DL, *TII, StackPtr, StackPtr,
                        -static_cast<int64_t>(FrameSize),
                        MachineInstr::FrameSetup);

  if (needsDwarfCFI(MF)) {
    CFIInstBuilder CFIBuilder(MBB, MBBI, MachineInstr::FrameSetup);
    CFIBuilder.buildDefCFAOffset(FrameSize);
  }

  // Layout at the bottom of the frame (low addresses):
  //   SP+0 : LR  (if saved)
  //   SP+4 : old FP (if HasFP; only when LR is also saved, else SP+0)
  //   SP+SaveSize .. : PEI locals
  //   FP = SP+FrameSize = incoming SP
  //
  // Outgoing stack args use real ADJCALLSTACKDOWN (hasReservedCallFrame is
  // false), which temporarily lowers SP below these save slots.
  if (SaveLR) {
    BuildMI(MBB, MBBI, DL, TII->get(SLOW32::STW))
        .addReg(StackPtr)
        .addReg(LinkReg)
        .addImm(0)
        .setMIFlag(MachineInstr::FrameSetup);

    if (needsDwarfCFI(MF)) {
      CFIInstBuilder CFIBuilder(MBB, MBBI, MachineInstr::FrameSetup);
      CFIBuilder.buildOffset(LinkReg, -static_cast<int64_t>(FrameSize));
    }
  }

  if (SaveFP) {
    const int64_t FPStoreOff = SaveLR ? 4 : 0;
    BuildMI(MBB, MBBI, DL, TII->get(SLOW32::STW))
        .addReg(StackPtr)
        .addReg(FramePtr)
        .addImm(FPStoreOff)
        .setMIFlag(MachineInstr::FrameSetup);

    if (needsDwarfCFI(MF)) {
      CFIInstBuilder CFIBuilder(MBB, MBBI, MachineInstr::FrameSetup);
      CFIBuilder.buildOffset(FramePtr,
                             -(static_cast<int64_t>(FrameSize) - FPStoreOff));
    }
  }

  if (HasFP) {
    // fp = sp + FrameSize  (points at incoming SP)
    emitAddImmediateChain(MBB, MBBI, DL, *TII, FramePtr, StackPtr,
                          static_cast<int64_t>(FrameSize),
                          MachineInstr::FrameSetup);

    if (needsDwarfCFI(MF)) {
      CFIInstBuilder CFIBuilder(MBB, MBBI, MachineInstr::FrameSetup);
      CFIBuilder.buildDefCFA(FramePtr, 0);
    }
    if (Realign)
      emitRealignSP(MBB, MBBI, DL, /*FromFP=*/false,
                    MachineInstr::FrameSetup);
  }

  // A call with stack arguments is made with SP lowered by their size.  When
  // it throws, control comes to a landing pad instead of to the code that
  // moves SP back.  Where the CFA is SP-relative the unwinder sees the
  // difference in the CFI and corrects SP itself (runtime/unwind.c); where
  // it is FP-relative the CFI says nothing, so the pad sets SP from FP.  A
  // dynamic alloca leaves no SP to compute here, and the epilogue there
  // takes SP from FP already.
  {
    const MachineFrameInfo &MFI = MF.getFrameInfo();
    if (HasFP && !MFI.hasVarSizedObjects() &&
        (!MFI.isMaxCallFrameSizeComputed() || MFI.getMaxCallFrameSize() != 0))
      for (MachineBasicBlock &Pad : MF) {
        if (!Pad.isEHPad())
          continue;
        MachineBasicBlock::iterator I = Pad.begin();
        while (I != Pad.end() && (I->isPHI() || I->isPosition()))
          ++I;
        DebugLoc PadDL = I != Pad.end() ? I->getDebugLoc() : DebugLoc();
        if (Realign)
          emitRealignSP(Pad, I, PadDL, /*FromFP=*/true,
                        MachineInstr::NoFlags);
        else
          emitAddImmediateChain(Pad, I, PadDL, *TII, StackPtr, FramePtr,
                                -static_cast<int64_t>(FrameSize),
                                MachineInstr::NoFlags);
      }
  }

  // The callee-saved registers PEI spills (r30/r31 are the fixed slots
  // above and never in this list) follow the prologue, one store each.
  // Describe where they went: an unwinder restores them from these slots
  // for the caller's frame, and a landing pad reading a callee-saved
  // register -- a loop counter, the catch selector -- otherwise sees the
  // value the innermost frame left in it.  Object offsets are from the
  // incoming SP, which is the CFA.
  if (needsDwarfCFI(MF)) {
    const MachineFrameInfo &MFI = MF.getFrameInfo();
    const std::vector<CalleeSavedInfo> &CSI = MFI.getCalleeSavedInfo();
    if (!CSI.empty()) {
      MachineBasicBlock::iterator After = MBBI;
      for (size_t I = 0; I < CSI.size() && After != MBB.end() &&
                         After->mayStore();
           ++I)
        ++After;
      CFIInstBuilder CFIBuilder(MBB, After, MachineInstr::FrameSetup);
      for (const CalleeSavedInfo &CS : CSI)
        CFIBuilder.buildOffset(CS.getReg(),
                               MFI.getObjectOffset(CS.getFrameIdx()) -
                                   (Realign ? 8 : 0));
    }
  }
}

void SLOW32FrameLowering::emitEpilogue(MachineFunction &MF,
                                       MachineBasicBlock &MBB) const {
  MachineFrameInfo &MFI = MF.getFrameInfo();
  const SLOW32InstrInfo *TII =
      static_cast<const SLOW32InstrInfo *>(MF.getSubtarget().getInstrInfo());

  // Before the block's terminators: a shrink-wrapped restore point need
  // not end in the return -- it may branch to it, or fall through.
  MachineBasicBlock::iterator MBBI = MBB.getFirstTerminator();
  DebugLoc DL = MBBI != MBB.end() ? MBBI->getDebugLoc() : DebugLoc();

  const bool HasFP = hasFP(MF);
  const bool SaveLR = needsLRSave(MF);
  const bool SaveFP = needsFPSave(MF);
  const bool Realign = isRealigned(MF);
  const uint64_t FrameSize =
      Realign ? getRealignTop(MF) : getAlignedFrameSize(MF);

  if (FrameSize == 0)
    return;

  // A dynamic alloca leaves SP below the static frame at the return, and
  // a realigned frame has it at a distance only the run knows, so
  // recompute it from FP (which points at the incoming SP) before touching
  // the save slots at SP+0/+4.
  if (MFI.hasVarSizedObjects() || Realign) {
    assert(HasFP && "variable-sized objects require a frame pointer");
    emitAddImmediateChain(MBB, MBBI, DL, *TII, StackPtr, FramePtr,
                          -static_cast<int64_t>(FrameSize),
                          MachineInstr::FrameDestroy);
  }

  // Before restoring, CFA must be SP-relative again if we had switched to FP.
  if (HasFP && needsDwarfCFI(MF)) {
    CFIInstBuilder CFIBuilder(MBB, MBBI, MachineInstr::FrameDestroy);
    CFIBuilder.buildDefCFA(StackPtr, FrameSize);
  }

  if (SaveLR) {
    BuildMI(MBB, MBBI, DL, TII->get(SLOW32::LDW), LinkReg)
        .addReg(StackPtr)
        .addImm(0)
        .setMIFlag(MachineInstr::FrameDestroy);

    if (needsDwarfCFI(MF)) {
      CFIInstBuilder CFIBuilder(MBB, MBBI, MachineInstr::FrameDestroy);
      CFIBuilder.buildRestore(LinkReg);
    }
  }

  if (SaveFP) {
    const int64_t FPStoreOff = SaveLR ? 4 : 0;
    BuildMI(MBB, MBBI, DL, TII->get(SLOW32::LDW), FramePtr)
        .addReg(StackPtr)
        .addImm(FPStoreOff)
        .setMIFlag(MachineInstr::FrameDestroy);

    if (needsDwarfCFI(MF)) {
      CFIInstBuilder CFIBuilder(MBB, MBBI, MachineInstr::FrameDestroy);
      CFIBuilder.buildRestore(FramePtr);
    }
  }

  emitAddImmediateChain(MBB, MBBI, DL, *TII, StackPtr, StackPtr,
                        static_cast<int64_t>(FrameSize),
                        MachineInstr::FrameDestroy);

  if (needsDwarfCFI(MF)) {
    CFIInstBuilder CFIBuilder(MBB, MBBI, MachineInstr::FrameDestroy);
    CFIBuilder.buildDefCFAOffset(0);
    // PEI restored the callee-saved registers before this point: each is
    // its own value again.  Without this the state an epilogue leaves (and
    // CFIFixup takes as "no frame" for the blocks laid out after it) still
    // had them in the frame just freed.
    for (const CalleeSavedInfo &CS : MFI.getCalleeSavedInfo())
      CFIBuilder.buildRestore(CS.getReg());
  }
}

// CFIFixup: a block laid out after one that has a frame, which itself has
// none (a shrink-wrapped early exit after the epilogue) -- the state on
// entry: the CFA at SP+0 and every register the prologue described in its
// own place.
void SLOW32FrameLowering::resetCFIToInitialState(
    MachineBasicBlock &MBB) const {
  MachineFunction &MF = *MBB.getParent();
  CFIInstBuilder CFIBuilder(MBB, MBB.begin(), MachineInstr::NoFlags);
  CFIBuilder.buildDefCFA(StackPtr, 0);
  if (needsLRSave(MF))
    CFIBuilder.buildRestore(LinkReg);
  if (needsFPSave(MF))
    CFIBuilder.buildRestore(FramePtr);
  for (const CalleeSavedInfo &CS : MF.getFrameInfo().getCalleeSavedInfo())
    CFIBuilder.buildRestore(CS.getReg());
}

MachineBasicBlock::iterator SLOW32FrameLowering::eliminateCallFramePseudoInstr(
    MachineFunction &MF, MachineBasicBlock &MBB,
    MachineBasicBlock::iterator I) const {
  const SLOW32InstrInfo *TII =
      static_cast<const SLOW32InstrInfo *>(MF.getSubtarget().getInstrInfo());

  if (!hasReservedCallFrame(MF)) {
    // Keep SP aligned across the call boundary too: the callee's
    // prologue math assumes an aligned incoming SP.
    int64_t Amount = alignSPAdjust(I->getOperand(0).getImm());
    if (Amount != 0) {
      bool Down = I->getOpcode() == SLOW32::ADJCALLSTACKDOWN;
      emitAddImmediateChain(MBB, I, I->getDebugLoc(), *TII, StackPtr,
                            StackPtr, Down ? -Amount : Amount);
      // Without a frame pointer the CFA is SP-relative, so moving SP for
      // the outgoing arguments moves it too.  Without this an unwinder at
      // the call -- an exception thrown by the callee -- took the CFA as
      // the prologue left it, read the saved LR from the outgoing argument
      // area and lost the frame: libc++'s __throw_system_error, which
      // passes an error_code on the stack, threw exceptions nothing could
      // catch (2026-10-20).
      if (!hasFP(MF) && needsDwarfCFI(MF)) {
        CFIInstBuilder CFIBuilder(MBB, I, MachineInstr::NoFlags);
        CFIBuilder.buildAdjustCFAOffset(Down ? Amount : -Amount);
      }
    }
  }

  return MBB.erase(I);
}

void SLOW32FrameLowering::processFunctionBeforeFrameFinalized(
    MachineFunction &MF, RegScavenger *RS) const {
  if (!RS)
    return;

  MachineFrameInfo &MFI = MF.getFrameInfo();

  // estimateStackSize can under-estimate, so use an 11-bit check (2047) to
  // give ourselves a safety margin over the 12-bit signed immediate range.
  // Include fixed prologue saves so SP-relative emergency slots stay in range.
  int64_t Estimate = static_cast<int64_t>(MFI.estimateStackSize(MF)) +
                     static_cast<int64_t>(getPrologueSaveSize(MF));
  if (!isInt<11>(Estimate)) {
    int FI = MFI.CreateSpillStackObject(4, Align(4));
    RS->addScavengingFrameIndex(FI);
  }
}
