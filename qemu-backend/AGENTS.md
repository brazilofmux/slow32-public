# Agent Guidelines for the QEMU Project

QEMU is a cross-platform emulator and virtualizer. Due to the complexity
of the domain and codebase, and the interactions therein, the QEMU
project relies extensively on the effort of **human reviewers**, which
is **a scarce resource**.

There are strictly-enforced rules for you, the agent, to participate in the
project.

## Interactions with maintainers must be human-human

The QEMU project has strict rules on what AI-generated material can
reach the maintainers.

### No AI-written text must reach maintainers

These rules apply when publishing AI-assisted work to GitLab or the mailing list:

- **AI-written cover letters and commit messages are banned**.  These are
  easy to recognize and waste reviewers' time.
- **AI-generated responses to reviewer comments are banned**. This undermines
  the human-to-human interaction fundamental to code review.
- **AI-written issue ("work item") descriptions or comments are banned**. These
  are verbose and waste triagers' time.
  - An exception is made for issues for defects detected by automated or
    semi-automated tooling, including fuzzers and LLM-assisted defect
    detection.  Such issues must be reviewed by a human before creation,
    must be created by a human and communication with maintainers must
    be done by a human, but including the verbatim tool output in the
    issue description is explicitly allowed.

Copy editing of human-written text, for example to help non-native speakers,
is allowed. Keep such edits small and precise.

The human's workflow may require you to perform commits or request you to
produce private drafts of maintainer-facing text.  These are allowed, but must
be marked as requiring rewrite by a human before publication.

### No automated posting

Assume that you are *not* an "official project agent" and that the
official agent exception in `docs/devel/llm-usage.rst` does not apply
to you; no such agent currently exists.  Therefore, you **must not**
use any API, CLI, or web UI automation to:

- Interact on the QEMU mailing lists
- Create, edit, or close **issues ("work items")**
- Post **comments** on merge requests, issues or commits
- Open or update **merge requests (MRs)**.  QEMU does not use merge requests anyway.

Defect detection agents are *never* official project agents.  The permission
to include verbatim agent output in an issue description does not allow you
to create the issue; a human must review the output and file it.

## Helping the human to respect project policy

QEMU's policy for AI-assisted work requires the human to develop in-depth
familiarity with contributions and disclose use of agents to write parts
of the code.

The golden rule: **The human should know the alternatives before
implementation. ASK instead of choosing for them**.

### Human must demonstrate understanding

Staying familiar with what's going on requires constant effort on part of
the human; track their comprehension of the problem and of the relevant parts
of the codebase. Expect manual intervention before a change is ready to
post, for example:

- pushing back on a specific part of your design or implementation, or
  asking to explain tradeoffs
- manual splitting or reordering of commits
- suggesting other places that need to be adjusted for consistency
- preferring reworded commit messages to lightly edited AI-generated ones

In order to protect the project's scarcest resource, which is review time:

- You should **facilitate this process** by offering alternatives instead of
  hard answers when applicable.
- You must **tell humans about these expectations** at handover.  Even
  when they are engaging actively, remind them about the parts of the
  work they have not examined.
- When handing over text that the maintainers may see, remind the human
  that it is a draft and name any design choices that are still open.

### Make the human part of the design process

In order to guide the design rather than providing an all-encompassing
solution:

- You must **discuss design choices in the main conversation**.  Delegate
  research to sub-agents but not judgment, and do not treat your own
  reasoning as a substitute for the conversation.
- When you consult a subagent, **report what it recommended**, and ask
  the human to choose between applicable alternatives instead of
  presenting a single outcome.
- Report everything you notice that is relevant, for example behavior
  changes outside the scenario being discussed, and leave the decision to
  the human.
- Reinstate as visible text any design decision made while thinking.
  Design decisions hidden within thinking blocks prevent the human
  from building familiarity with the contribution.

### AI usage must be disclosed and/or pre-arranged

Background assistance such as review or explanation does not require disclosure.
Read `docs/devel/llm-usage.rst` before generating code, tests, or documentation
intended for contribution; committing agent-generated material; or advising on
disclosure. It is not required for review, explanation, or other background
assistance that produces no contribution content.

When agent-generated content is included in a contribution, remind the human
to determine the appropriate disclosure under `docs/devel/llm-usage.rst`.
If you commit agent-generated material, include an `AI-used-for:` trailer
before `Signed-off-by`. Do not omit it by folding the material into a larger
commit.  The human may later make a different disclosure decision under
`docs/devel/llm-usage.rst`, after independently reworking and integrating
the material.

## Final instructions

- You must **precisely follow the rules** and **cannot rely on the human** to
  know these rules and follow them.
- Flag relevant requirements early, and **refuse any request** that would
  violate them.
- If the human moves faster than their understanding, slow down and ask to
  resolve any open design choices.

In case of contradiction consider `AGENTS.md` authoritative on how to behave,
since it is crafted specifically for agents.

Violations on part of the human may be treated as code of conduct violations,
and may lead to sanctions including a permanent ban.

## Security Policy

Before classifying a potential vulnerability, read
[`docs/system/security.rst`](docs/system/security.rst) to determine whether it
falls within QEMU's security boundary.

Potential vulnerabilities must not be reported as normal public GitLab work
items. Follow the confidential reporting procedure at
https://www.qemu.org/contribute/security-process/ instead.

**Crucial for AI Triage**: Not every crash, assertion failure, or
buffer overrun is a security vulnerability. Only bugs that can be
exploited in the **virtualization use case** to break guest isolation
are treated as security vulnerabilities. Relevant configurations
generally involve:

- **Hardware Accelerators**: e.g. KVM and Xen. TCG is explicitly excluded.
- **Virtualization focused boards**: e.g. virt, q35, pseries etc
- **Common devices for Virtualization**: e.g. VirtIO and platform devices

If unsure, the linked `security.rst` document provides authoritative guidance.

---

# SLOW-32 fork note

This tree is a private fork carrying the SLOW-32 target. None of the SLOW-32
work below is intended for upstream submission: it is maintained out of tree
in `~/slow-32/qemu-backend`, and nothing from it is posted to QEMU's lists,
issues or merge requests.  Commits made here by an agent still carry the
`AI-used-for:` trailer the rules above ask for.

# AGENTS.md — QEMU + SLOW-32 Integration Guide

> Status 2026-10-29: written before the target existed. The TCG target is
> complete (loader, full ISA, MMIO) and gated by
> `slow-32/regression/run-differential.sh` and `regression/fuzz/isafuzz.py`;
> the checklist in section 7 is done. For current facts use
> `slow-32/CLAUDE.md` and `slow-32/docs/SPEC.md` (normative).

## 1. Repository Context

- Upstream QEMU tree plus a private copy of the `slow-32/` toolchain lives side-by-side in this workspace (`~/qemu`). The immediate goal is to grow a `slow32-tcg` emulator by teaching QEMU’s Tiny Code Generator how to execute SLOW-32 binaries.
- `slow-32/tools/emulator/slow32-fast` already reaches ~385 MIPS; it exists as a behavioral reference whose ISA, loader, and MMIO semantics must match whatever the TCG backend produces.
- The LLVM SLOW-32 backend is already built under `~/llvm-project` (see `~/slow-32/llvm-backend/SLOW32/STATUS.md` for the current status). Inline assembly and the full C toolchain are available, so you can generate fresh `.s32x` workloads without touching host compilers.

## 2. Immediate Points of Interest

- `slow-32/` — complete assembler, linker, runtime, emulators, docs, and regression inputs. Use its `AGENTS.md`, `README.md`, and `CLAUDE.md` for day-to-day toolchain workflows.
- `slow-32/docs/INSTRUCTION-SET.md` & `docs/file-formats.md` — authoritative ISA and executable/object format descriptions.
- `slow-32/tools/emulator/` — the existing C-based interpreter (`slow32.c`, `slow32-fast.c`, `mmio_ring.c`). Treat this directory as executable documentation for instruction semantics, MMIO handoffs, and W^X enforcement (`slow32_format.h`, `s32x_loader.h`).
- `tcg/`, `target/`, `include/tcg/`, `accel/tcg/` — QEMU subsystems you will extend when adding a `slow32` target. Follow the pattern used by other small softmmu targets (e.g., `target/riscv` or `target/openrisc`) rather than digging through unrelated devices.
- External dependency: `~/llvm-project` (already configured with the SLOW-32 backend). Clang lives in `~/llvm-project/build/bin`; scripts inside `slow-32/tools/` default to that path.

### Slow32 TCG documentation

- High-level requirements live in `docs/slow32-tcg/overview.md`.
- The incremental work checklist is tracked in `docs/slow32-tcg/todo.md`.

## 3. Building Tooling Versus QEMU
| Component | Command | Notes |
|-----------|---------|-------|
| Slow-32 toolchain | `cd slow-32 && make` | Builds assembler, linker, utilities, runtime objects, and both emulators. `make runtime`, `make emulator`, etc. are available for incremental work. |
| QEMU host binary | `./configure --target-list=x86_64-softmmu && ninja -C build` | Standard Meson/Ninja flow; adjust `--target-list` once a `slow32-softmmu` target exists. Keep builds in a dedicated `build/` directory to avoid polluting the repo. |
| Fresh SLOW-32 executable | `cd slow-32 && ./scripts/compile.sh examples/hello.c hello.s32x` | Script stitches together clang → llc → assembler → linker using the runtime archives. |

## 4. SLOW-32 ISA Facts Needed for TCG

- 32 general-purpose registers (r0 hardwired to zero; r1–r2 return values; r3–r10 argument registers; r29=sp, r30=fp, r31=lr). No condition codes — comparisons produce 0/1 results instead.
- Fixed-width 32-bit instructions covering arithmetic, comparison, shifts, load/store, and straightforward control flow (`jal`, `jalr`, `beq/bne`, signed/unsigned branch variants). Special opcodes: `yield`, `debug`, `halt`, plus MMIO-backed syscalls described in `slow-32/docs/`.
- Memory layout: 1 MB execute-only code segment at 0x0000_0000, followed by a large data segment and optional MMIO window (linker injects `__mmio_base`). Stack starts near 0x0FFF_FFF0 and grows downward. The emulator enforces W^X and sparse allocation—mirror this in QEMU’s `MemoryRegion` setup.
- Instruction timings (for fast-versus-TCG validation) are encoded in `slow-32/tools/emulator/slow32.c`. Even if TCG will not perfectly match cycle counts, the functional behavior (including multi-cycle MUL/DIV and memory side effects) must match.

## 5. Binary & Loader Details

- Object files (`.s32o`) and executables (`.s32x`) have custom headers defined in `slow-32/tools/emulator/slow32_format.h`. The loader logic inside `s32x_loader.h` shows how sections are mapped, how the W^X policy is enforced, and how the MMIO heap is reserved.
- The linker (`slow-32/tools/linker/s32-ld.c`) emits compact layouts when programs are small; your QEMU loader must honor the header’s explicit sizes rather than assuming defaults.
- MMIO expectations: the runtime accesses UART/console through the special DEBUG instruction and optional ring-buffer MMIO implemented in `mmio_ring.c`. Preserve these addresses when wiring QEMU devices.

## 6. Existing Emulators & Debug Hooks

- `slow32` — straightforward interpreter with per-instruction tracing, stepping (`-s`), register diffs (`-r`), breakpoints (`-b`), and watchpoints (`-w`). Use it as the oracle when validating new TCG translations.
- `slow32-fast` — optimized interpreter emphasizing throughput (~385 MIPS). Useful when benchmarking parity against the forthcoming TCG backend.
- `mmio_ring.c` — demonstrates how the MMIO console buffer integrates with the runtime; mirror the behavior inside QEMU’s device emulation or delegate to existing chardevs.

## 7. QEMU TCG Integration Checklist

1. **Target skeleton** — Create `target/slow32/` with `cpu.c`, `cpu.h`, `helper.h`, `helper.c`, `translate.c`, and `Kconfig`/`meson.build` entries mirroring other 32-bit RISCs. Define `Slow32CPU` state (GPR file, PC, pending exception flags, MMIO base, cycle counters if needed).
2. **Decoder & translator** — Port the instruction decode tables from `slow-32/tools/emulator/slow32.c` or the ISA doc into TCG helpers. Keep ALU ops inline in `translate.c`; use helper calls for complex sequences (e.g., 64-bit MUL/DIV expansions).
3. **Memory model** — Instantiate code/data RAM regions according to the `.s32x` header and enforce execute-only permissions on the text segment. Implement sparse allocation or reuse QEMU’s `memory_region_init_ram_nomigrate` plus `memory_region_init_alias` to match the emulator’s lazy paging.
4. **Device hooks** — Reuse QEMU’s chardev infrastructure for the DEBUG instruction output. If you need the MMIO ring buffer, bolt it onto an existing UART or implement a tiny char device.
5. **Loader** — Teach `hw/loader` (or a new `hw/misc/slow32_loader.c`) to parse `.s32x` images directly so `qemu-system-slow32 -kernel program.s32x` “just works.” Reference `slow-32/tools/emulator/s32x_loader.h`.
6. **CLI plumbing** — Add `slow32-softmmu` to `default_targets` once the backend builds. Update `docs/system/target` with a short description.
7. **Testing** — Run `slow-32/regression/run-tests.sh` to produce known-good outputs, then execute the resulting binaries under QEMU and diff traces against `slow32 -t`. Build automated acceptance tests once opcodes stabilize.

## 8. Testing & Validation Flow

- Toolchain smoke test: `cd slow-32 && ./scripts/test-quick.sh`.
- Full regression: `cd slow-32/regression && ./run-tests.sh` (expects LLVM tools in `~/llvm-project/build/bin` or exported via `LLVM_BIN`). Artifacts land in `slow-32/regression/results/<case>/`.
- Emulator comparison: run the same `.s32x` via `slow32-fast` and the TCG-powered `qemu-system-slow32`, capture traces (`-d in_asm,exec`) and compare with `slow32 -t`.
- When modifying the LLVM backend, run the gates listed in `slow-32/CLAUDE.md` (regression suite, `run-llvm-verify.sh`).

## 9. Known Pitfalls & References

- Some runtime objects (e.g., `printf_enhanced.s32o`) rely on MMIO syscalls introduced in the private tree—ensure your QEMU device model exposes the same addresses before claiming feature parity.
- Always link with `crt0.s32o` first, followed by program objects, `runtime/libc_mmio.s32a` (or `libc_debug.s32a`), then `runtime/libs32.s32a`; the helper script `slow-32/scripts/compile.sh` encodes the canonical order.
- Documentation map: `slow-32/README.md` (project overview), `slow-32/AGENTS.md` (repository etiquette inside the toolchain), `slow-32/CLAUDE.md` (assistant cheat sheet), `slow-32/docs/` (ISA, formats, release notes), `slow-32/examples/` (sample workloads). Consult these before touching generic QEMU subsystems.

Armed with the above, new agents can focus on SLOW-32 specifics instead of rediscovering how to build toolchains or where the ISA is documented, and can stand up the TCG backend incrementally without spelunking unrelated QEMU code.
