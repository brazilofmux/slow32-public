#!/usr/bin/env python3
"""manual.py -- the SLOW-32 manuals (docs/manuals/NAME): their examples
held to the toolchain, and the books made from their chapters.

    python3 -I scripts/manual.py check NAME [--engines] [--oracle] [CHAPTER ...]
    python3 -I scripts/manual.py build NAME [html|pdf|all]
    python3 -I scripts/manual.py list

A manual is docs/manuals/NAME: manual.yaml (title, subtitle, status,
then `chapters:` and a `- file.md` line for each, in order, and
`appendices:` likewise) and the chapters.  An appendix's headings are
unnumbered in the book; its title says which it is.  docs/manuals/common holds what every manual shares: the
PDF's LaTeX additions (header.tex) and the HTML's style (manual.css).

An example is a fenced code block whose first class names its
language, `asm` (SLOW-32 assembly), `c`, `cobol`, `pli`, `fortran`, `pascal`,
`basic`, `xbase`, `islisp` or `forth`;
what it must do is in its other classes and attributes:

    ```{.asm .assemble}     assembles, no message (.compile is the same,
                            for any language: translates, no message)
    ```{.asm .refuse expect="unknown instruction"}
                            the assembler (or compiler) refuses it, with
                            that text
    ```{.asm .run}          assembled, linked and run on the reference
                            interpreter; the ```{.output}``` block after
                            it is what it must write (a ```{.input}```
                            block between them is its standard input)
    ```{.c .run}            the same, compiled by clang for SLOW-32; in
                            a manual whose manual.yaml says `compiler:
                            stage08`, compiled as s32kcc compiles it --
                            stage08's cc.s32x, s32-as.s32x and
                            s32-ld.s32x on the DBT, with the kit's
                            libm.s32a and libc.s32a -- and opts="-DX"
                            are cc's options, which may name further
                            .c {.file} blocks to link with it.  With
                            --oracle clang builds it too, and its
                            program must write the same, but for one
                            marked .unlike, where the text says why
    ```{.cobol .run}        the same, compiled by s32-cobc and linked by
                            cobol/compile.sh; opts="-free -std=2002"
                            are its options, which may name a .c or
                            .cbl {.file} to link with it; .body puts
                            IDENTIFICATION DIVISION and PROGRAM-ID
                            before the text
    ```{.pli .run}          the same, compiled by pli and linked by
                            pli/compile.sh; opts="--strict" are its
                            options, which may name a further .pli
                            {.file} to link with it; its output is
                            compared without the blanks that end
                            its lines (PUT LIST leaves one); .body
                            makes the text the statements of a main
                            procedure, EX
    ```{.fortran .run}      the same, compiled by f77 and linked by
                            fortran/compile.sh: fixed form, or free
                            form with .free, preprocessed (ex.F,
                            ex.F90) with .pre; opts may name a further
                            .f or .f90 {.file} (a module) to compile
                            before it; .body makes the text the
                            statements of a main program, EX
    ```{.pascal .run}       the same, compiled by p7 and linked by
                            pascal/compile.sh: ISO 7185, or Turbo
                            Pascal with .turbo, whose units are
                            {.file} blocks named NAME.pas (or p7's
                            own); opts may name a {.file} segment
                            to link with it; .body makes the text
                            the statements of a program, EX
    ```{.basic .run}        the same three times over, and each must write
                            the output shown: compiled by s32-bc (the
                            QuickBASIC compiler), compiled by s32-sbc
                            (the SLOW BASIC compiler), and run by the
                            interpreter.  .any: a program QuickBASIC does
                            not load, which s32-bc must refuse and the
                            other two run.  .refuse is s32-bc's refusal,
                            or with .any the SLOW BASIC compiler's
    ```{.xbase .run}        twice: compiled by s32-xbc (the Clipper
                            dialect) and run by the interpreter (the
                            dBASE III PLUS dialect; SET TALK OFF, DO
                            ex, QUIT), and each must write the output
                            shown.  Where the two dialects differ, a
                            ```{.output .interp}``` block and a
                            ```{.output .compiled}``` block say each
                            one's.  .compiled: a program only the
                            compiler takes; .interp: one only the
                            interpreter runs.  An {.input} block is
                            the keyboard (the interpreter reads it
                            after DO ex).  The blank line a first ?
                            writes is not shown.  .screen: run with
                            the terminal, the {.input} block its keys
                            and the output the screen it leaves --
                            its rows from the top, as
                            xbase/tests/screen.py renders the
                            terminal's output -- in a
                            ```{.output .screen}``` block (with .interp
                            or .compiled after .screen for one
                            dialect's), whose lines may be a screen's
                            80 columns
    ```{.islisp .run}       run by the ISLISP interpreter, islisp.s32x
                            ex.lsp (-l islisp/lib, for import).  An
                            error no handler takes ends it with status
                            1 and its class on standard error: say so
                            with status="1" stderr="<DOMAIN-ERROR>".
                            With --oracle the example also runs under
                            Easy-ISLisp (islisp/tests/oracle.sh) and
                            must write the same standard output, but
                            for one marked .unlike, where the text
                            says why the two differ
    ```{.forth .run}        ex.fth INCLUDED by the Forth kernel
                            (forth/kernel.s32x) with the prelude: the
                            prelude, an INCLUDED line and the {.input}
                            block are its standard input, which is not
                            a terminal, so there are no prompts.  With
                            --oracle it also runs under gforth (gforth
                            ex.fth, the {.input} block its input), which
                            must write the same, but for one marked
                            .unlike, where the text says why
    ```{.forth .forthc .run}
                            ex.fth compiled by forthc (forthc/compile.sh;
                            .hosted for --hosted), and the program run
                            with the {.input} block as its input; with
                            --oracle gforth too.  .forthc .refuse
                            expect="text": forthc refuses it, saying so
    ```{.pli .warn expect="not declared"}
                            compiles, with a message holding that text
    ```{.asm}               a fragment: shown, not assembled

A block ```{.file name="custrec.cpy"} is a file every later example of
its chapter finds in its directory (a copybook, a program's input):
shown, and written out, not checked itself.  In an xBase chapter one
named NAME.frm or NAME.lbl holds the answers to CREATE REPORT's or
CREATE LABEL's questions, a line each, and the interpreter makes the
form from them (table="prog": DO prog first, for a table the contents
need open).

Attributes of a .run example: status="N", the exit status it must
end with (0 if not given); stderr="text", text its standard error
must hold (a fault's diagnostic); args="a b", its arguments;
env="NAME=value ...", variables added to its environment.  An
assembly example that defines _start is linked alone, as the machine
sees it; any other is linked after crt0 with the C library
(libm, libc_mmio, libs32) and a host-interface window, as compilers
link.

`check` also holds every line of a code block to 72 columns, which is
what the PDF's page holds.  With --engines every .run example also
runs on slow32-fast and slow32-dbt (and qemu-system-slow32 when it is
built) and must do there exactly what it does on the reference.

`build` writes out/manuals/NAME/NAME.md (the chapters joined, the
commit in the title block), NAME.html by the host's pandoc, and
NAME.pdf by pandoc and xelatex in a container (podman, the image
localhost/pandoc, --network=none; no TeX on the host).
"""
import atexit, os, re, shutil, subprocess, sys, tempfile

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
MANUALS = os.path.join(ROOT, 'docs', 'manuals')
COMMON = os.path.join(MANUALS, 'common')
AS = os.path.join(ROOT, 'tools', 'assembler', 'slow32asm')
LD = os.path.join(ROOT, 'tools', 'linker', 's32-ld')
RT = os.path.join(ROOT, 'runtime')
COBC = os.path.join(ROOT, 'cobol', 'out', 's32-cobc')
COBOL_SH = os.path.join(ROOT, 'cobol', 'compile.sh')
PLI = os.path.join(ROOT, 'pli', 'out', 'pli')
PLI_SH = os.path.join(ROOT, 'pli', 'compile.sh')
F77 = os.path.join(ROOT, 'fortran', 'out', 'f77')
F77_SH = os.path.join(ROOT, 'fortran', 'compile.sh')
P7 = os.path.join(ROOT, 'pascal', 'out', 'p7')
P7_SH = os.path.join(ROOT, 'pascal', 'compile.sh')
SBC = os.path.join(ROOT, 'sbc')
SBASIC = os.path.join(ROOT, 'sbasic', 'sbasic.s32x')
XBASE = os.path.join(ROOT, 'xbase', 'xbase.s32x')
XBC_SH = os.path.join(ROOT, 'xbc', 'compile-prg.sh')
FORTHC_SH = os.path.join(ROOT, 'forthc', 'compile.sh')
ISLISP = os.path.join(ROOT, 'islisp', 'out', 'islisp.s32x')
ISLISP_LIB = os.path.join(ROOT, 'islisp', 'lib')
ORACLE_SH = os.path.join(ROOT, 'islisp', 'tests', 'oracle.sh')
FORTH_KERNEL = os.path.join(ROOT, 'forth', 'kernel.s32x')
FORTH_PRELUDE = os.path.join(ROOT, 'forth', 'prelude.fth')
S08 = os.path.join(ROOT, 'selfhost', 'stage08')
S32_AR = os.path.join(ROOT, 'tools', 'utilities', 's32-ar')
GFORTH = shutil.which('gforth') or '/opt/homebrew/bin/gforth'
LANGS = ('asm', 'c', 'cobol', 'pli', 'fortran', 'pascal', 'basic', 'xbase', 'islisp', 'forth')
CLANG = os.environ.get('CLANG', os.path.expanduser('~/llvm-project/build/bin/clang'))
ENGINES = {
    'slow32': os.path.join(ROOT, 'tools', 'emulator', 'slow32'),
    'slow32-fast': os.path.join(ROOT, 'tools', 'emulator', 'slow32-fast'),
    'slow32-dbt': os.path.join(ROOT, 'tools', 'dbt', 'slow32-dbt'),
    'qemu': os.path.expanduser('~/qemu/build/qemu-system-slow32'),
}


def config(name):
    """manual.yaml: `key: value` lines and `chapters:` and `appendices:`
    lists (the standard library only: no YAML module).  The chapters
    come back with the appendices after them; meta['appendices'] names
    the appendices."""
    meta, chapters, inlist = {'appendices': set()}, [], None
    for line in open(os.path.join(MANUALS, name, 'manual.yaml'), encoding='utf-8'):
        line = line.rstrip('\n')
        if not line.strip() or line.lstrip().startswith('#'):
            continue
        if line.startswith(('chapters:', 'appendices:')):
            inlist = line.split(':')[0]
            continue
        if inlist and line.lstrip().startswith('- '):
            f = line.lstrip()[2:].split('#')[0].strip()
            chapters.append(f)
            if inlist == 'appendices':
                meta['appendices'].add(f)
            continue
        inlist = None
        k, _, v = line.partition(':')
        meta[k.strip()] = v.strip().strip('"')
    return meta, chapters


FENCE = re.compile(r'^```\{([^}]*)\}[ \t]*\n(.*?)^```[ \t]*$', re.M | re.S)
CODE = re.compile(r'^```[^\n]*\n(.*?)^```[ \t]*$', re.M | re.S)
ATTR = re.compile(r'(\.[\w-]+)|(#[\w-]+)|([\w-]+)="([^"]*)"')
INPUT = re.compile(r'\s*```\{\.input\}[ \t]*\n(.*?)^```[ \t]*$', re.M | re.S)
OUTPUT = re.compile(r'\s*```\{\.output(?: \.screen)?\}[ \t]*\n(.*?)^```[ \t]*$', re.M | re.S)
OUTPUT_AS = re.compile(r'\s*```\{\.output (?:\.screen )?\.(interp|compiled)\}[ \t]*\n(.*?)^```[ \t]*$', re.M | re.S)


def long_lines(text):
    for m in CODE.finditer(text):
        first = text.count('\n', 0, m.start(1)) + 1
        width = 80 if m.group(0).startswith('```{.output .screen') else 72   # a screen is 80 wide
        for i, l in enumerate(m.group(1).split('\n')):
            if len(l) > width:
                yield first + i


def examples(text):
    """(line, language, classes, attributes, body, input, output)."""
    for m in FENCE.finditer(text):
        classes, attrs = [], {}
        for c, _, k, v in ATTR.findall(m.group(1)):
            if c:
                classes.append(c[1:])
            elif k:
                attrs[k] = v
        if not classes or classes[0] not in LANGS:
            continue
        line = text.count('\n', 0, m.start()) + 1
        inp = out = None
        if 'run' in classes:
            im = INPUT.match(text, m.end())
            om = OUTPUT.match(text, im.end() if im else m.end())
            inp = im.group(1) if im else ''
            out = om.group(1) if om else None
            if classes[0] == 'xbase' and out is None:
                # one dialect's output, then the other's
                out, at = {}, im.end() if im else m.end()
                while (om := OUTPUT_AS.match(text, at)):
                    out[om.group(1)] = om.group(2)
                    at = om.end()
                out = out or None
        yield line, classes[0], classes[1:], attrs, m.group(2), inp, out


def tool(argv, **kw):
    return subprocess.run(argv, capture_output=True, text=True, **kw)


BODY = '       IDENTIFICATION DIVISION.\n       PROGRAM-ID. EX.\n'
PLI_BODY = 'EX: PROCEDURE OPTIONS(MAIN);\n%sEND EX;\n'
F77_BODY = '      PROGRAM EX\n%s      END\n'
F90_BODY = 'program ex\n%send program ex\n'
PAS_BODY = 'program ex(input, output);\nbegin\n%send.\n'


def source(d, lang, cls, body):
    """The example written out as its language's source file."""
    if lang == 'cobol':
        src = os.path.join(d, 'ex.cbl')
        if 'body' in cls:
            body = BODY + body
    elif lang == 'pli':
        src = os.path.join(d, 'ex.pli')
        if 'body' in cls:
            body = PLI_BODY % body
    elif lang == 'fortran':
        ext = '.f90' if 'free' in cls else '.f'
        src = os.path.join(d, 'ex' + (ext.upper() if 'pre' in cls else ext))
        if 'body' in cls:
            body = (F90_BODY if 'free' in cls else F77_BODY) % body
    elif lang == 'pascal':
        src = os.path.join(d, 'ex.pas')
        if 'body' in cls:
            body = PAS_BODY % body
    else:
        src = os.path.join(d, {'c': 'ex.c', 'basic': 'ex.bas', 'xbase': 'ex.prg', 'islisp': 'ex.lsp',
                            'forth': 'ex.fth'}.get(lang, 'ex.s'))
    open(src, 'w', encoding='utf-8').write(body)
    return src


def pascal(d, cls, args):
    """pascal/compile.sh, with the compiler named: unnamed, the script
    would build it."""
    return tool(['bash', P7_SH] + (['--tp'] if 'turbo' in cls else []) + args,
                cwd=d, env=dict(os.environ, P7=os.environ.get('P7', P7)))


def basic(d, src, exe, compiler):
    """compile-bc.sh or compile-bas.sh, with the compiler named: unnamed,
    the script would build it."""
    os.makedirs(os.path.join(d, 'sbc-work'), exist_ok=True)
    return tool(['bash', os.path.join(SBC, compiler), os.path.basename(src), exe], cwd=d,
                env=dict(os.environ, SBC_WORK=os.path.join(d, 'sbc-work'),
                         S32_BC=os.path.join(SBC, 's32-bc'), S32_SBC=os.path.join(SBC, 's32-sbc')))


def forthc(d, cls, src, exe):
    """forthc/compile.sh, its work in d."""
    return tool(['bash', FORTHC_SH] + (['--hosted'] if 'hosted' in cls else []) +
                [os.path.basename(src), exe], cwd=d)


_s08_libs = []


def stage08_libs():
    """The kit's libm.s32a and libc.s32a, made once a run from stage08's
    lib/ as the kit makes them (kit-archives.sh): their directory."""
    if not _s08_libs:
        out = tempfile.mkdtemp(prefix='manual-s08-')
        atexit.register(shutil.rmtree, out, True)
        r = tool(['bash', os.path.join(S08, 'kit-archives.sh'), os.path.join(S08, 'lib'), out, S32_AR])
        if r.returncode:
            sys.exit('kit-archives.sh: ' + r.stdout + r.stderr)
        _s08_libs.append(out)
    return _s08_libs[0]


def stage08(d, src, attrs, exe=None):
    """C by stage08 cc as s32kcc compiles it, the tools on the DBT: the
    example to d/ex.s, or with exe linked there with the {.file} sources
    opts names.  (return code, cc's messages, or the tool's that failed)."""
    dbt = ENGINES['slow32-dbt']
    opts = attrs.get('opts', '').split()
    srcs = [src] + ([os.path.join(d, o) for o in opts if o.endswith('.c')] if exe else [])
    flags = [o for o in opts if not o.endswith('.c')]
    msgs, objs = '', []
    for i, c in enumerate(srcs):
        base = os.path.join(d, 'ex' if i == 0 else f'ex{i}')
        r = tool([dbt, os.path.join(S08, 'cc.s32x'), '-I', os.path.join(S08, 'include')] + flags +
                 [c, base + '.s'], cwd=d)
        msgs += r.stdout + r.stderr
        if r.returncode or not exe:
            return r.returncode, msgs
        r = tool([dbt, os.path.join(S08, 's32-as.s32x'), base + '.s', base + '.s32o'], cwd=d)
        if r.returncode:
            return r.returncode, 's32-as: ' + r.stdout + r.stderr
        objs.append(base + '.s32o')
    libs = stage08_libs()
    r = tool([dbt, os.path.join(S08, 's32-ld.s32x'), '-o', exe, '--mmio', '64K', os.path.join(S08, 'lib', 'crt0.s32o')] +
             objs + [os.path.join(libs, 'libm.s32a'), os.path.join(libs, 'libc.s32a')], cwd=d)
    if r.returncode or not os.path.exists(exe):
        return r.returncode or 1, 's32-ld: ' + r.stdout + r.stderr
    return 0, msgs


def clang_exe(d, src, attrs, exe):
    """The same C by clang, its options and {.file} sources as opts names them."""
    opts = attrs.get('opts', '').split()
    return tool([CLANG, '--target=slow32-unknown-none', '-O2'] + opts + [src, '-o', exe],
                cwd=d, env=dict(os.environ, SLOW32_HOME=ROOT))


def xbc(d, src, exe):
    """xbc/compile-prg.sh, its work in d."""
    return tool(['bash', XBC_SH, os.path.basename(src), exe], cwd=d,
                env=dict(os.environ, XBC_WORK=os.path.join(d, 'xbc-work')))


def translate(d, lang, cls, attrs, body, cc='clang'):
    """Compile (or assemble) only: (return code, the messages)."""
    src = source(d, lang, cls, body)
    if lang == 'c' and cc == 'stage08':
        return stage08(d, src, attrs)
    if lang == 'forth' and 'forthc' in cls:
        r = forthc(d, cls, src, os.path.join(d, 'ex.s32x'))
        return r.returncode, r.stdout + r.stderr
    if lang == 'xbase':
        r = xbc(d, src, os.path.join(d, 'ex.s32x'))
        return r.returncode, r.stdout + r.stderr
    if lang == 'basic':
        r = basic(d, src, os.path.join(d, 'ex.s32x'), 'compile-bas.sh' if 'any' in cls else 'compile-bc.sh')
        return r.returncode, r.stderr
    if lang == 'pascal':
        # through the script, which finds a Turbo program's units
        r = pascal(d, cls, ['-c', src, os.path.join(d, 'ex.s32o')])
        return r.returncode, r.stdout + r.stderr
    if lang == 'cobol':
        r = tool([COBC] + attrs.get('opts', '').split() + ['-o', os.path.join(d, 'ex.s'), src])
    elif lang == 'pli':
        r = tool([PLI] + attrs.get('opts', '').split() + [src, os.path.join(d, 'ex.s')], cwd=d)
    elif lang == 'fortran':
        r = tool([F77, src, os.path.join(d, 'ex.s')], cwd=d)
    elif lang == 'c':
        r = tool([CLANG, '--target=slow32-unknown-none', '-O2', '-c', src,
                  '-o', os.path.join(d, 'ex.o')], env=dict(os.environ, SLOW32_HOME=ROOT))
    else:
        r = tool([AS, src, os.path.join(d, 'ex.s32o')])
    return r.returncode, r.stdout + r.stderr


def build_exe(d, lang, cls, attrs, body, cc='clang'):
    """The example as d/ex.s32x: (ok, the messages)."""
    exe = os.path.join(d, 'ex.s32x')
    if lang == 'c' and cc == 'stage08':
        rc, msg = stage08(d, source(d, lang, cls, body), attrs, exe)
        return rc == 0, msg
    if lang == 'basic':
        src = source(d, lang, cls, body)
        r = basic(d, src, exe, 'compile-bc.sh')
        if 'any' in cls:
            if r.returncode == 0:
                return False, 's32-bc takes it: not an .any example'
        elif r.returncode:
            return False, r.stderr
        r = basic(d, src, os.path.join(d, 'ex2.s32x') if 'any' not in cls else exe, 'compile-bas.sh')
        return r.returncode == 0, r.stderr
    if lang == 'islisp':
        # the interpreter is the program; ex.lsp its argument
        source(d, lang, cls, body)
        shutil.copy(ISLISP, exe)
        return True, ''
    if lang == 'forth' and 'forthc' in cls:
        r = forthc(d, cls, source(d, lang, cls, body), exe)
        return r.returncode == 0, r.stdout + r.stderr
    if lang == 'forth':
        # the kernel is the program; ex.fth what its input INCLUDEs
        source(d, lang, cls, body)
        shutil.copy(FORTH_KERNEL, exe)
        return True, ''
    if lang == 'xbase':
        src = source(d, lang, cls, body)
        if 'interp' in cls:
            return True, ''
        r = xbc(d, src, exe)
        return r.returncode == 0, r.stdout + r.stderr
    if lang == 'pascal':
        r = pascal(d, cls, [source(d, lang, cls, body), exe] + attrs.get('opts', '').split())
        return r.returncode == 0, r.stdout + r.stderr
    if lang in ('cobol', 'pli', 'fortran'):
        src = source(d, lang, cls, body)
        # in the example's directory, so opts may name a C source or a
        # second program given as a {.file} block; those follow the
        # example, which compile.sh takes as the first
        opts = attrs.get('opts', '').split()
        files = [o for o in opts if o.endswith(('.cbl', '.pli', '.c', '.s32o', '.f', '.f90'))]
        flags = [o for o in opts if o not in files]
        sh = COBOL_SH if lang == 'cobol' else PLI_SH if lang == 'pli' else F77_SH
        if lang == 'fortran':
            # a module compiles before the program that uses it
            r = tool(['bash', sh] + files + [src, '-o', exe], cwd=d)
        else:
            r = tool(['bash', sh] + flags + [src] + files + ['-o', exe], cwd=d)
        return r.returncode == 0, r.stdout.replace(exe, '').strip() + r.stderr
    if lang == 'c':
        src = os.path.join(d, 'ex.c')
        open(src, 'w', encoding='utf-8').write(body)
        r = tool([CLANG, '--target=slow32-unknown-none', '-O2', src, '-o', exe],
                 env=dict(os.environ, SLOW32_HOME=ROOT))
        return r.returncode == 0, r.stdout + r.stderr
    src = os.path.join(d, 'ex.s')
    obj = os.path.join(d, 'ex.s32o')
    open(src, 'w', encoding='utf-8').write(body)
    r = tool([AS, src, obj])
    if r.returncode:
        return False, r.stdout + r.stderr
    if re.search(r'^\s*_start\s*:', body, re.M):
        r = tool([LD, '-o', exe, obj])
    else:
        r = tool([LD, '--mmio', '64K', '-o', exe, os.path.join(RT, 'crt0.s32o'), obj,
                  os.path.join(RT, 'libm.s32a'), os.path.join(RT, 'libc_mmio.s32a'), os.path.join(RT, 'libs32.s32a')])
    return r.returncode == 0, r.stdout + r.stderr


# The engines' own lines around a program's output (their banners and
# statistics), as regression/run-differential.sh strips them; what is
# left, trailing blank lines aside, must agree between engines.
BANNER = re.compile(r'^(Starting execution|MMIO enabled|HALT at|Program halted|Exit code:|'
                    r'Instructions executed|Simulated cycles:|Wall time:|Performance:|'
                    r'Cycles:|slow32: native intrinsics detected:|slow32: math intercepts:|'
                    r'  mem[a-z]*: +0x[0-9a-f]*$|  strlen: +0x[0-9a-f]*$)|instructions/second')


def program_output(text):
    lines = [l for l in text.replace('\r\n', '\n').split('\n') if not BANNER.search(l)]
    while lines and not lines[-1].strip():
        lines.pop()
    return lines


def run_on(engine, exe, inp, args, env=None):
    argv = [ENGINES[engine]]
    if engine == 'qemu':
        # the guest's arguments go in -append (s32run --qemu does the same)
        argv += ['-machine', 'slow32-tcg', '-nographic', '-monitor', 'none', '-kernel', exe]
        if args:
            argv += ['-append', args]
    else:
        if engine == 'slow32':
            argv.append('-q')
        argv.append(exe)
        if args:
            argv += ['--'] + args.split() if engine == 'slow32' else args.split()
    # in the example's own directory, where a program's files go
    extra = dict(kv.split('=', 1) for kv in (env or '').split())
    r = subprocess.run(argv, input=inp, capture_output=True, text=True, timeout=60,
                       cwd=os.path.dirname(exe), env=dict(os.environ, **extra))
    # (what moves a terminal's cursor is not text to print in a book)
    return r.returncode, re.sub(r'\x1b\[[0-9;]*[A-Za-z]', '', r.stdout), r.stderr


def files_before(text, line):
    """The {.file name=...} blocks above a line: {name: (contents, attributes)}."""
    out = {}
    for m in FENCE.finditer(text):
        if text.count('\n', 0, m.start()) + 1 >= line:
            break
        cls = ATTR.findall(m.group(1))
        if any(c == '.file' for c, _, _, _ in cls):
            kv = dict((k, v) for _, _, k, v in cls if k)
            if kv.get('name'):
                out[kv['name']] = (m.group(2), kv)
    return out


def xbase_form(d, fn, answers, kv):
    """An xBase {.file} named NAME.frm or NAME.lbl: the answers to CREATE
    REPORT's or CREATE LABEL's questions, one a line, which the
    interpreter is given to make the form (after DO the program its
    table="prog" names, when the contents need the table open).  None,
    or why it was not made."""
    shutil.copy(XBASE, os.path.join(d, 'xbase.s32x'))
    stem, ext = os.path.splitext(fn)
    what = 'REPORT' if ext.lower() == '.frm' else 'LABEL'
    stdin = 'SET TALK OFF\nSET SAFETY OFF\n' + (f'DO {kv["table"]}\n' if kv.get('table') else '') + \
            f'CREATE {what} {fn}\n' + answers + 'QUIT\n'
    r = subprocess.run([ENGINES['slow32'], '-q', '--deny', 'term', 'xbase.s32x'], input=stdin,
                       capture_output=True, text=True, timeout=60, cwd=d)
    if r.returncode or f'DEFINITION {fn.upper()} CREATED' not in r.stdout.upper().replace('\n', ' '):
        return f'CREATE {what} {fn} did not make it: {r.stdout.strip()[-300:]}'
    return None


def islisp_oracle(text, line, body, inp, out, failing=False, args=''):
    """The example under Easy-ISLisp: the same standard output, or why
    not.  An example that ends in an error (failing) need only have its
    output first, as Easy-ISLisp writes its report of the error on the
    standard output.  Its directory is under the tree, which podman's
    VM shares (it does not share /tmp).  The program's arguments go
    after the file, without islisp's --."""
    base = os.path.join(ROOT, 'out', 'manuals', '.oracle')
    os.makedirs(base, exist_ok=True)
    with tempfile.TemporaryDirectory(dir=base) as d:
        for fn, (body2, kv) in files_before(text, line).items():
            open(os.path.join(d, fn), 'w', encoding='utf-8').write(body2)
        open(os.path.join(d, 'ex.lsp'), 'w', encoding='utf-8').write(body)
        words = [w for w in args.split() if w != '--']
        r = subprocess.run(['bash', ORACLE_SH, os.path.join(d, 'ex.lsp')] + words, input=inp,
                           capture_output=True, text=True, timeout=120)
        if r.returncode == 2 and 'oracle.sh:' in r.stderr:
            return 'no oracle: ' + r.stderr.strip()[:200]
        got, want = program_output(r.stdout), program_output(out)
        if (got[:len(want)] if failing else got) != want:
            return 'Easy-ISLisp writes otherwise (mark it .unlike, and say why):\n' + \
                ''.join(f'  oracle | {l}\n' for l in r.stdout.split('\n'))
    return None


def forth_input(inp):
    """A Forth example's standard input: the prelude, the line that
    INCLUDEs ex.fth, then the example's own input."""
    return open(FORTH_PRELUDE, encoding='utf-8').read() + 'S" ex.fth" INCLUDED\n' + (inp or '')


def forth_oracle(text, line, body, inp, out):
    """The example under gforth: the same output, or why not."""
    if not os.path.exists(GFORTH):
        return 'no oracle: gforth is not installed'
    with tempfile.TemporaryDirectory() as d:
        for fn, (body2, kv) in files_before(text, line).items():
            open(os.path.join(d, fn), 'w', encoding='utf-8').write(body2)
        open(os.path.join(d, 'ex.fth'), 'w', encoding='utf-8').write(body)
        r = subprocess.run([GFORTH, 'ex.fth', '-e', 'bye'], input=inp or '', cwd=d,
                           capture_output=True, text=True, timeout=60)
        if program_output(r.stdout) != program_output(out):
            return 'gforth writes otherwise (mark it .unlike, and say why):\n' + \
                ''.join(f'  gforth | {l}\n' for l in (r.stdout + r.stderr).split('\n'))
    return None


def check(name, engines, only=(), oracle=False):
    meta, chapters = config(name)
    cc = meta.get('compiler', 'clang')
    if only:   # chapters named (14-reports.md, or 14-reports)
        chapters = [c for c in chapters if c in only or c[:-3] in only]
    n = bad = 0
    for ch in chapters:
        text = open(os.path.join(MANUALS, name, ch), encoding='utf-8').read()
        for line in long_lines(text):
            bad += 1
            print(f'FAIL {ch}:{line}: a line of code past 72 columns')
        for line, lang, cls, attrs, body, inp, out in examples(text):
            kinds = [c for c in cls if c in ('assemble', 'compile', 'refuse', 'warn', 'run')]
            if not kinds:
                continue
            where = f'{ch}:{line}'
            n += 1
            why = None
            with tempfile.TemporaryDirectory() as d:
                for fn, (body2, kv) in files_before(text, line).items():
                    if lang == 'xbase' and fn.lower().endswith(('.frm', '.lbl')):
                        why = why or xbase_form(d, fn, body2, kv)
                    else:
                        open(os.path.join(d, fn), 'w', encoding='utf-8').write(body2)
                if kinds[0] in ('assemble', 'compile', 'refuse', 'warn'):
                    rc, msg = translate(d, lang, cls, attrs, body, cc)
                if kinds[0] in ('assemble', 'compile'):
                    if rc or msg.strip():
                        why = f'expected it to {kinds[0]} without a message: rc {rc}: ' \
                              f'{msg.strip()[:200]}'
                elif kinds[0] == 'warn':
                    if rc or attrs.get('expect', '') not in msg:
                        why = f'expected it to compile with "{attrs.get("expect", "")}", ' \
                              f'got rc {rc}: {msg.strip()[:200]}'
                elif kinds[0] == 'refuse':
                    if rc == 0 or attrs.get('expect', '') not in msg:
                        why = f'expected a refusal with "{attrs.get("expect", "")}", ' \
                              f'got rc {rc}: {msg.strip()[:200]}'
                if kinds[0] == 'run' and not why:
                    if out is None:
                        why = 'a .run example with no {.output} block after it'
                    else:
                        ok, msg = build_exe(d, lang, cls, attrs, body, cc)
                        if not ok:
                            why = f'does not build: {msg.strip()[:300]}'
                        elif lang == 'xbase':
                            why = xbase_judge(d, cls, attrs, inp, out, engines)
                        elif lang == 'forth':
                            why = judge(os.path.join(d, 'ex.s32x'), attrs,
                                        inp if 'forthc' in cls else forth_input(inp), out, engines, lang)
                            if not why and oracle and 'unlike' not in cls:
                                why = forth_oracle(text, line, body, inp, out)
                        elif lang == 'islisp':
                            a = dict(attrs, args=('-l ' + ISLISP_LIB + ' ex.lsp ' + attrs.get('args', '')).strip())
                            why = judge(os.path.join(d, 'ex.s32x'), a, inp, out, engines, lang)
                            if not why and oracle and 'unlike' not in cls:
                                why = islisp_oracle(text, line, body, inp, out, attrs.get('status', '0') != '0', attrs.get('args', ''))
                        else:
                            why = judge(os.path.join(d, 'ex.s32x'), attrs, inp, out, engines, lang)
                            if not why and lang == 'basic':
                                why = basic_others(d, cls, attrs, inp, out)
                            if not why and lang == 'c' and cc == 'stage08' and oracle and 'unlike' not in cls:
                                why = c_oracle(d, attrs, inp, out)
            if why:
                bad += 1
                print(f'FAIL {where}: {why}')
    print(f'manual {name}: {n} examples, {bad} failures')
    return bad == 0


def c_oracle(d, attrs, inp, out):
    """The example built by clang, which must do what stage08's build did."""
    exe = os.path.join(d, 'ex-clang.s32x')
    r = clang_exe(d, os.path.join(d, 'ex.c'), attrs, exe)
    if r.returncode:
        return 'clang does not build it (mark it .unlike, and say why): ' + (r.stdout + r.stderr).strip()[:300]
    why = judge(exe, attrs, inp, out, False, 'c')
    return 'built by clang (mark it .unlike, and say why): ' + why if why else None


def basic_others(d, cls, attrs, inp, out):
    """The same program by s32-sbc (unless that is what was judged) and
    under the interpreter."""
    if 'any' not in cls:
        why = judge(os.path.join(d, 'ex2.s32x'), attrs, inp, out, False)
        if why:
            return 'by s32-sbc: ' + why
    ip = os.path.join(d, 'sbasic.s32x')
    shutil.copy(SBASIC, ip)
    a = dict(attrs, args=('ex.bas ' + attrs.get('args', '')).strip())
    why = judge(ip, a, inp, out, False)
    return 'under the interpreter: ' + why if why else None


def xbase_text(raw, interp):
    """What an xBase program wrote, as the book shows it: the
    interpreter's banner, its prompts for DO and QUIT (and bare prompts
    before QUIT's), the blank line
    the first ? starts with and trailing newlines taken off."""
    t = raw.replace('\r\n', '\n')
    t = re.sub(r'\x1b\[[0-9;]*[A-Za-z]', '', t)
    if interp:
        t = t.split('\n', 3)[3] if t.count('\n') >= 3 else ''
        if t.startswith('. . '):
            t = t[4:]
        while t.endswith('. '):   # QUIT's prompt, and one an answer's newline left
            t = t[:-2].rstrip('\n')
    t = t.rstrip('\n')
    return t[1:] if t.startswith('\n') else t


def xbase_screen(d, raw):
    """The screen an xBase program left: xbase/tests/screen.py's rows,
    from the top to the last with text, without their numbers or the
    cursor's line."""
    path = os.path.join(d, 'screen.raw')
    open(path, 'wb').write(raw)
    r = subprocess.run([sys.executable, '-I', os.path.join(ROOT, 'xbase', 'tests', 'screen.py'), path],
                       capture_output=True, text=True)
    rows = {}
    for l in r.stdout.split('\n')[1:]:
        m = re.match(r' *(\d+)\|(.*)$', l)
        if m:
            rows[int(m.group(1))] = m.group(2).rstrip()
    return '\n'.join(rows.get(i, '') for i in range(max(rows) + 1)) if rows else ''


def xbase_judge(d, cls, attrs, inp, out, engines):
    """The example compiled (d/ex.s32x) and under the interpreter, each
    held to its output: out is one text for both or {dialect: text}."""
    want_rc = int(attrs.get('status', '0'))
    ways = ['compiled', 'interp']
    if 'compiled' in cls:
        ways = ['compiled']
    elif 'interp' in cls:
        ways = ['interp']
    shutil.copy(XBASE, os.path.join(d, 'xbase.s32x'))
    env = dict(os.environ, **dict(kv.split('=', 1) for kv in attrs.get('env', '').split()))
    screen = 'screen' in cls
    deny = [] if screen else ['--deny', 'term']
    if screen and 'interp' in ways:   # the program ends the run: no prompt left on the screen
        open(os.path.join(d, 'ex.prg'), 'a', encoding='utf-8').write('\nQUIT\n')
    for way in ways:
        want = out if isinstance(out, str) else out.get(way)
        if want is None:
            return f'no {{.output .{way}}} block'
        want = want.rstrip('\n')
        got = None
        for e in (('slow32', 'slow32-fast', 'slow32-dbt') if engines else ('slow32',)):
            if way == 'compiled':
                argv, stdin = [ENGINES[e], '-q'] + deny + ['ex.s32x'], inp
            else:
                argv = [ENGINES[e], '-q'] + deny + ['xbase.s32x']
                stdin = 'SET TALK OFF\nDO ex\n' + inp + ('' if screen else 'QUIT\n')
            if screen:
                r = subprocess.run(argv, input=stdin.encode(), capture_output=True, timeout=60, cwd=d, env=env)
                r.stdout, r.stderr = r.stdout, r.stderr.decode('utf-8', 'replace')
                so = xbase_screen(d, r.stdout)
            else:
                r = subprocess.run(argv, input=stdin, capture_output=True, text=True, timeout=60, cwd=d, env=env)
                so = '\n'.join(program_output(xbase_text(r.stdout, way == 'interp')))
            if got is None:
                got = (r.returncode, so, r.stderr)
                if so != want:
                    return f'{way}: output differs:\n' + ''.join(f'   got | {l}\n' for l in so.split('\n')) + \
                           ''.join(f'  want | {l}\n' for l in want.split('\n'))
                if way == 'compiled' and r.returncode != want_rc:
                    return f'compiled: exit status {r.returncode}, not {want_rc} ({r.stderr.strip()[:200]})'
            elif (r.returncode, so) != got[:2]:
                return f'{way}: {e} differs from the reference: status {r.returncode}, output {so[:200]!r}'
    return None


def judge(exe, attrs, inp, out, engines, lang=None):
    want_rc = int(attrs.get('status', '0'))
    def norm(text):
        # PUT LIST ends every item with a blank (G 8.8.2.4), and
        # Fortran's list-directed output pads its items as gfortran
        # does, so a line ends in blanks the book cannot show:
        # compared without them
        if lang not in ('pli', 'fortran'):
            return text
        return '\n'.join(l.rstrip(' ') for l in text.split('\n'))
    rc, so, se = run_on('slow32', exe, inp, attrs.get('args'), attrs.get('env'))
    so = norm(so)
    if so != out:
        return 'output differs:\n' + ''.join(f'   got | {l}\n' for l in so.split('\n')) + \
               ''.join(f'  want | {l}\n' for l in out.split('\n'))
    if rc != want_rc:
        return f'exit status {rc}, not {want_rc} ({se.strip()[:200]})'
    if attrs.get('stderr', '') not in se:
        return f'standard error lacks "{attrs["stderr"]}": {se.strip()[:200]}'
    if engines:
        for e in ('slow32-fast', 'slow32-dbt', 'qemu'):
            if not os.path.exists(ENGINES[e]):
                continue
            got = run_on(e, exe, inp, attrs.get('args'), attrs.get('env'))
            if got is None:
                continue
            rc2, so2, se2 = got
            if e == 'qemu' and 'No tube: ' in so2 + se2:
                continue                # (qemu has no tube to draw on)
            if rc2 != rc or program_output(norm(so2)) != program_output(so):
                return f'{e} differs from the reference: status {rc2}, output {so2[:200]!r}'
    return None


def assemble(name):
    meta, chapters = config(name)
    out = os.path.join(ROOT, 'out', 'manuals', name)
    os.makedirs(out, exist_ok=True)
    commit = tool(['git', '-C', ROOT, 'log', '-1', '--format=%h %cs']).stdout.split()
    head = ['---']
    for k in ('title', 'subtitle', 'author'):
        if k in meta:
            head.append(f'{k}: "{meta[k]}"')
    if commit:
        head.append(f'date: "{meta.get("status", "")} -- from {commit[0]}, {commit[1]}"')
    head.append('---\n')
    parts = ['\n'.join(head)]
    for ch in chapters:
        text = open(os.path.join(MANUALS, name, ch), encoding='utf-8').read().rstrip('\n') + '\n'
        # what an example reads and writes, labelled as such in the book
        text = re.sub(r'^```\{\.input\}', '\n*Input:*\n\n```{.input}', text, flags=re.M)
        text = re.sub(r'^```\{\.output\}[ \t]*\n```[ \t]*$', '*It writes nothing to standard output.*', text, flags=re.M)
        text = re.sub(r'^```\{\.output\}', '\n*Output:*\n\n```{.output}', text, flags=re.M)
        text = re.sub(r'^```\{\.output \.interp\}', '\n*Output, interpreted:*\n\n```{.output}', text, flags=re.M)
        text = re.sub(r'^```\{\.output \.compiled\}', '\n*Output, compiled:*\n\n```{.output}', text, flags=re.M)
        text = re.sub(r'^```\{\.file name="([^"]*\.(?:frm|lbl))"[^}]*\}',
                      '\n*The form `\\1`, as CREATE REPORT or CREATE LABEL is answered:*\n\n```{.file}',
                      text, flags=re.M | re.I)
        text = re.sub(r'^```\{\.file name="([^"]*)"\}', '\n*The file `\\1`:*\n\n```{.file}', text, flags=re.M)
        if ch in meta['appendices']:
            text = unnumbered(text)
        parts.append(text)
    md = os.path.join(out, name + '.md')
    open(md, 'w', encoding='utf-8').write('\n'.join(parts))
    return md, out


def unnumbered(text):
    """Every heading outside a code block marked {.unnumbered}."""
    out, fence = [], False
    for line in text.split('\n'):
        if line.startswith('```'):
            fence = not fence
        elif not fence and re.match(r'#{1,6} ', line) and not line.endswith('}'):
            line += ' {.unnumbered}'
        out.append(line)
    return '\n'.join(out)


def build(name, what):
    md, out = assemble(name)
    common = ['-f', 'markdown', '--toc', '--toc-depth=2', '--number-sections']
    if what in ('html', 'all'):
        r = subprocess.run(['pandoc'] + common + [
            '-s', '--embed-resources', '--css', os.path.join(COMMON, 'manual.css'),
            md, '-o', os.path.join(out, name + '.html')])
        if r.returncode:
            sys.exit('manual: pandoc (html) failed')
        print(f'manual: {os.path.relpath(os.path.join(out, name + ".html"), ROOT)}')
    if what in ('pdf', 'all'):
        rel = lambda p: os.path.relpath(p, ROOT)
        r = subprocess.run(['podman', 'run', '--rm', '--network=none',
                            '-v', f'{ROOT}:/data', '-w', '/data', 'localhost/pandoc'] + common + [
            '--pdf-engine=xelatex',
            '-V', 'documentclass=report', '-V', 'papersize=letter',
            '-V', 'geometry=margin=1in', '-V', 'fontsize=10pt',
            '-V', 'mainfont=DejaVu Serif', '-V', 'sansfont=DejaVu Sans',
            '-V', 'monofont=DejaVu Sans Mono', '-V', 'monofontoptions=Scale=0.85',
            '-V', 'colorlinks=true',
            '--include-in-header', rel(os.path.join(COMMON, 'header.tex')),
            rel(md), '-o', rel(os.path.join(out, name + '.pdf'))])
        if r.returncode:
            sys.exit('manual: pandoc (pdf, in the container) failed')
        print(f'manual: {os.path.relpath(os.path.join(out, name + ".pdf"), ROOT)}')


def manuals():
    return sorted(d for d in os.listdir(MANUALS)
                  if os.path.exists(os.path.join(MANUALS, d, 'manual.yaml')))


def main():
    a = sys.argv[1:]
    if not a:
        sys.exit(__doc__)
    if a[0] == 'list':
        for m in manuals():
            print(m, '--', config(m)[0].get('title', ''))
        return
    if len(a) < 2 or a[1] not in manuals():
        sys.exit(f'manual: which manual?  ({", ".join(manuals())})')
    if a[0] == 'check':
        flags = ('--engines', '--oracle')
        sys.exit(0 if check(a[1], '--engines' in a[2:], [c for c in a[2:] if c not in flags],
                            '--oracle' in a[2:]) else 1)
    if a[0] == 'build':
        build(a[1], a[2] if len(a) > 2 else 'all')
        return
    sys.exit(__doc__)


if __name__ == '__main__':
    main()
