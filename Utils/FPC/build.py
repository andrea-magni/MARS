# Compiles a MARS program (or unit) with FPC trunk and its Unicode RTL, Win64 (experimental, see README.md).
#
#   python build.py --fpc C:\FPC\trunk <program.dpr> [more fpc options, e.g. -dDEBUG -g -gl]
#
# Search paths: MARS Source, the Indy and mORMot copies made by prepare.py. Output in the out folder next to
# this script, always rebuilt from scratch (FPC trunk may crash recompiling over existing ppu files).
import argparse, os, shutil, subprocess, sys

HERE = os.path.dirname(os.path.abspath(__file__))
MARS = os.path.normpath(os.path.join(HERE, '..', '..'))

def main():
    a = argparse.ArgumentParser(description='Builds a MARS program with FPC trunk (Unicode RTL, Win64)')
    a.add_argument('--fpc', required=True, help='FPC trunk install folder')
    a.add_argument('--lib', default=os.path.join(HERE, 'lib'), help='the folder prepared by prepare.py')
    a.add_argument('--out', default=os.path.join(HERE, 'out'))
    a.add_argument('source')
    o, extra = a.parse_known_args()

    ppc = os.path.join(o.fpc, 'bin', 'x86_64-win64', 'ppcx64.exe')
    units = os.path.join(o.fpc, 'units', 'x86_64-win64-unicodertl')
    mormot = os.path.join(o.lib, 'mormot', 'src')
    for p in (ppc, units, os.path.join(o.lib, 'indy'), mormot):
        if not os.path.exists(p):
            sys.exit('not found: %s (see README.md)' % p)
    shutil.rmtree(o.out, ignore_errors=True)
    os.makedirs(o.out)

    paths = [os.path.join(MARS, 'Source'), os.path.join(o.lib, 'indy')] \
        + [os.path.join(mormot, s) for s in ('core', 'crypt', 'lib')]
    args = [ppc, '-n', '-tunicodertl', '-dUNICODERTL',
            '-Municodestrings', '-Mdelphiunicode', '-Mfunctionreferences', '-Manonymousfunctions',
            '-Fu' + os.path.join(units, '*'),
            '-FNSystem', '-FNData', '-FNWinApi', '-FNXml', '-FNSystem.Net',
            '-Fi' + mormot, '-FU' + o.out, '-FE' + o.out, '-vew'] \
        + ['-Fu' + p for p in paths] + ['-Fi' + p for p in paths] + extra + [os.path.abspath(o.source)]
    sys.exit(subprocess.call(args))

if __name__ == '__main__':
    main()
