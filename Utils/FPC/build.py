# Compiles a MARS program (or unit) with FPC trunk and its Unicode RTL, x86_64 or aarch64 (experimental, see README.md).
#
#   python build.py --fpc <FPC install folder> [--target win64|linux|darwin] <program.dpr> [more fpc options, e.g. -dDEBUG -g -gl]
#
# Search paths: MARS Source, the Indy and mORMot copies made by prepare.py. Output in the out folder next to
# this script, always rebuilt from scratch (FPC trunk may crash recompiling over existing ppu files).
# The target defaults to the host. From Windows, --target linux only checks that everything compiles (-s: no
# assembler nor linker, see README.md); build on Linux to get a program.
import argparse, glob, os, platform, shutil, subprocess, sys

HERE = os.path.dirname(os.path.abspath(__file__))
MARS = os.path.normpath(os.path.join(HERE, '..', '..'))

def find(fpc, patterns, what):
    for p in patterns:
        found = sorted(glob.glob(os.path.join(fpc, p)))
        if found:
            return found[-1]
    sys.exit('%s not found in %s (see README.md)' % (what, fpc))

def main():
    a = argparse.ArgumentParser(description='Builds a MARS program with FPC trunk (Unicode RTL, x86_64 or aarch64)')
    a.add_argument('--fpc', required=True, help='FPC trunk install folder')
    a.add_argument('--target', choices=['win64', 'linux', 'darwin'],
                   default='win64' if os.name == 'nt' else 'darwin' if sys.platform == 'darwin' else 'linux')
    a.add_argument('--lib', default=os.path.join(HERE, 'lib'), help='the folder prepared by prepare.py')
    a.add_argument('--out', default=os.path.join(HERE, 'out'))
    a.add_argument('source')
    o, extra = a.parse_known_args()
    # the CPU of this machine: aarch64 only on Linux (an ARM NAS, a Mac with Docker) and macOS, never cross compiled
    arm = os.name != 'nt' and platform.machine().lower() in ('aarch64', 'arm64') and o.target != 'win64'
    cpu, compiler = ('aarch64', 'ppca64') if arm else ('x86_64', 'ppcx64')

    check_only = os.name == 'nt' and o.target == 'linux'
    # Windows layout: bin\x86_64-win64, units; Linux layout (make install): lib/fpc/<version>/...
    # ppcx64-x80: a Windows compiler built with -dFPC_SOFT_FPUX80, needed for Linux (80-bit Extended)
    ppc = find(o.fpc, [os.path.join('bin', 'x86_64-win64', 'ppcx64-x80.exe')] if check_only else
                      [os.path.join('bin', 'x86_64-win64', 'ppcx64.exe'), os.path.join('lib', 'fpc', '*', compiler)],
               'the compiler')
    units = find(o.fpc, [os.path.join(p, 'units', '%s-%s-unicodertl' % (cpu, o.target)) for p in ('', 'lib/fpc/*')],
                 'the Unicode RTL for ' + o.target)
    mormot = os.path.join(o.lib, 'mormot', 'src')
    for p in (os.path.join(o.lib, 'indy'), mormot):
        if not os.path.isdir(p):
            sys.exit('not found: %s (run prepare.py first)' % p)
    shutil.rmtree(o.out, ignore_errors=True)
    os.makedirs(o.out, exist_ok=True)

    # also the folder of the program (its own units) and tests (the test units, for MARSTests.dpr; lower case in the
    # repository, which matters on Linux)
    paths = [os.path.join(MARS, 'Source'), os.path.dirname(os.path.abspath(o.source)), os.path.join(MARS, 'tests'),
             os.path.join(o.lib, 'indy')] \
        + [os.path.join(mormot, s) for s in ('core', 'crypt', 'lib')]
    # TaurusTLS, when prepare.py was given it
    taurustls = os.path.join(o.lib, 'taurustls')
    if os.path.isdir(taurustls):
        paths.append(taurustls)
        extra = ['-dMARS_TAURUSTLS'] + extra
    if o.target == 'linux' and not check_only:
        # crtbegin.o and crtend.o (linking with libc, e.g. for threads): fpc.cfg would name their folder, -n skips it
        try:
            paths_l = ['-Fl' + os.path.dirname(subprocess.check_output(['gcc', '-print-libgcc-file-name'], text=True).strip())]
        except OSError:
            sys.exit('gcc not found: it gives the folder of crtbegin.o, needed to link on Linux')
    elif o.target == 'darwin':
        # the macOS SDK of the Xcode command line tools: the system libraries to link with (-n skips fpc.cfg)
        try:
            sdk = subprocess.check_output(['xcrun', '--show-sdk-path'], text=True).strip()
        except OSError:
            sys.exit('xcrun not found: install the Xcode command line tools (xcode-select --install)')
        paths_l = ['-XR' + sdk, '-Fl' + os.path.join(sdk, 'usr', 'lib')]
    else:
        paths_l = []
    args = [ppc, '-n', '-T' + o.target, '-tunicodertl', '-dUNICODERTL',
            '-Municodestrings', '-Mdelphiunicode', '-Mfunctionreferences', '-Manonymousfunctions',
            '-Fu' + os.path.join(units, '*'),
            '-FNSystem', '-FNData', '-FNWinApi', '-FNUnixApi', '-FNLinuxApi', '-FNXml', '-FNSystem.Net',
            '-Fi' + mormot, '-FU' + o.out, '-FE' + o.out, '-vew'] \
        + (['-s'] if check_only else []) \
        + paths_l \
        + ['-Fu' + p for p in paths] + ['-Fi' + p for p in paths] + extra + [os.path.abspath(o.source)]
    code = subprocess.call(args)
    if code == 0 and check_only:
        print('compiled for Linux (check only: no program, build on Linux for that)')
    sys.exit(code)

if __name__ == '__main__':
    main()
