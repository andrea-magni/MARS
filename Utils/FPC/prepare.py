# Prepares Indy and mORMot 2 for the Free Pascal Unicode RTL (experimental MARS FPC build, see README.md).
#
#   python prepare.py --fpc-src C:\src\fpc --mormot C:\src\mORMot2 [--indy <Indy10 folder>] [--out <folder>]
#
# Copies the sources into <out>\indy and <out>\mormot (default: the lib folder next to this script), writes the
# RTL unit names in their uses clauses in full (Classes -> System.Classes, BaseUnix -> UnixApi.Base: with -FN a
# short name would load a second copy of the unit, with types incompatible with the ones MARS sees) and applies
# the patches below. The same copies serve Windows and Linux.
# The originals are not touched. Each patch must match exactly once, or the script stops.
import argparse, os, re, shutil, stat, sys

HERE = os.path.dirname(os.path.abspath(__file__))
MARS = os.path.normpath(os.path.join(HERE, '..', '..'))

INDY_PATCHES = [
 ('IdCompilerDefines.inc', "  // on an as-needed basis...\n  {$MODE Delphi}",
  "  // on an as-needed basis...\n  // MARS FPC build: the Unicode RTL, String = UnicodeString as in MARS\n  {$IFDEF UNICODERTL}{$MODE DelphiUnicode}{$ELSE}{$MODE Delphi}{$ENDIF}"),
 ('IdCompilerDefines.inc', "// NOTE: Do not define UNICODE here.  The compiler defines\n// the symbol automatically.\n",
  "// NOTE: Do not define UNICODE here.  The compiler defines\n// the symbol automatically.\n// MARS FPC build: the Windows API of the FPC Unicode RTL is the Ansi one (WinApi.Windows is\n// built without UNICODE), so Indy takes its String/API mismatch path\n{$IFDEF UNICODERTL}{$UNDEF UNICODE}{$ENDIF}\n"),
 ('IdGlobal.pas', "function TIdMBCSEncoding.GetChars(const ABytes: PByte; AByteCount: Integer; AChars: PWideChar;",
  "function TIdMBCSEncoding.GetChars(const ABytes: PByte; AByteCount: Integer; AChars: PIdWideChar;"),
 ('IdGlobal.pas', "  {$ELSE}\n  TIdLibFuncName = String;\n  PIdLibFuncNameChar = PChar;\n  {$ENDIF}",
  "  {$ELSEIF DEFINED(WINDOWS) and DEFINED(STRING_UNICODE_MISMATCH)} // MARS FPC build: Ansi GetProcAddress\n  TIdLibFuncName = AnsiString;\n  PIdLibFuncNameChar = PAnsiChar;\n  {$ELSE}\n  TIdLibFuncName = String;\n  PIdLibFuncNameChar = PChar;\n  {$ENDIF}"),
 ('IdGlobal.pas', "  Result := SysUtils.AnsiStrScan(Str, Chr);",
  "  Result := {$IFDEF UNICODERTL}StrScan{$ELSE}SysUtils.AnsiStrScan{$ENDIF}(Str, Chr); // MARS FPC build"),
 ('IdGlobalProtocols.pas', "  {$ELSE}\n  TIdFileName = String;\n  PIdFileNameChar = PChar;",
  "  {$ELSEIF DEFINED(WINDOWS) and DEFINED(STRING_UNICODE_MISMATCH)} // MARS FPC build: Ansi file API\n  TIdFileName = AnsiString;\n  PIdFileNameChar = PAnsiChar;\n  {$ELSE}\n  TIdFileName = String;\n  PIdFileNameChar = PChar;"),
 ('IdComponent.pas', "const\n  IdStati: array[TIdStatus] of string = (",
  "{$IFDEF UNICODERTL}\n// MARS FPC build: FPC cannot initialize a typed constant with resourcestrings in Unicode mode\nvar\n  IdStati: array[TIdStatus] of string;\n{$ELSE}\nconst\n  IdStati: array[TIdStatus] of string = ("),
 ('IdComponent.pas', "                RSStatusText);\n",
  "                RSStatusText);\n{$ENDIF}\n"),
 ('IdComponent.pas', "\nend.",
  "\n{$IFDEF UNICODERTL}\ninitialization\n  IdStati[hsResolving] := RSStatusResolving;\n  IdStati[hsConnecting] := RSStatusConnecting;\n  IdStati[hsConnected] := RSStatusConnected;\n  IdStati[hsDisconnecting] := RSStatusDisconnecting;\n  IdStati[hsDisconnected] := RSStatusDisconnected;\n  IdStati[hsStatusText] := RSStatusText;\n  IdStati[ftpTransfer] := RSStatusText;\n  IdStati[ftpReady] := RSStatusText;\n  IdStati[ftpAborted] := RSStatusText;\n{$ENDIF}\nend."),
 ('IdSSLOpenSSL.pas', "    name: PAnsiChar('Load file into cache');",
  "    name: 'Load file into cache'; // MARS FPC build: no PAnsiChar cast of a Unicode literal in a constant"),
]

# the FPC Windows unit has the Ansi API only, and lacks some declarations mORMot expects with UNICODE
MORMOT_PATCHES = [
 ('src/core/mormot.core.os.pas', "  _AW = 'A';\n\ntype\n  /// low-level API structure, not defined in old Delphi versions\n",
  "  _AW = 'A';\n{$endif UNICODE}\n{$if not defined(UNICODE) or defined(FPC)}\ntype\n  /// low-level API structure, not defined in old Delphi versions\n"),
 ('src/core/mormot.core.os.pas', "    wReserved: Byte;\n  end;\n\n{$endif UNICODE}\n\n{$endif OSWINDOWS}",
  "    wReserved: Byte;\n  end;\n\n{$ifend}\n\n{$endif OSWINDOWS}"),
 ('src/core/mormot.core.os.pas', "  HResInfo := FindResource(Instance, ResourceName, ResType);",
  "  HResInfo := {$if defined(UNICODERTL) and defined(OSWINDOWS)}FindResourceW{$else}FindResource{$ifend}(Instance, ResourceName, ResType);"),
 ('src/core/mormot.core.os.pas', "  result := FindResource(Instance, ResourceName, ResType) <> 0;",
  "  result := {$if defined(UNICODERTL) and defined(OSWINDOWS)}FindResourceW{$else}FindResource{$ifend}(Instance, ResourceName, ResType) <> 0;"),
 ('src/core/mormot.core.os.windows.inc', "{$ifndef UNICODE} // 64-bit aware Windows API missing on FPC and oldest Delphi",
  "{$if not defined(UNICODE) or defined(FPC)} // 64-bit aware Windows API missing on FPC and oldest Delphi"),
 ('src/core/mormot.core.os.windows.inc', "  stdcall; external kernel32;\n\n{$endif UNICODE}\n\nfunction CoCreateGuid",
  "  stdcall; external kernel32;\n\n{$ifend}\n\nfunction CoCreateGuid"),
 ('src/core/mormot.core.os.windows.inc', "  stdcall; external kernel32 name 'GetVersionExA';\n{$endif UNICODE}",
  "  stdcall; external kernel32 name 'GetVersionExA';\n{$else}{$ifdef FPC}\nfunction GetVersionEx(var lpVersionInformation: TOSVersionInfoEx): BOOL;\n  stdcall; external kernel32 name 'GetVersionExW';\n{$endif FPC}\n{$endif UNICODE}"),
 ('src/core/mormot.core.os.windows.inc', "  result := Windows.GetModuleHandle(lpModuleName); // call either A or W API",
  "  result := {$ifdef UNICODERTL}Windows.GetModuleHandleW{$else}Windows.GetModuleHandle{$endif}(lpModuleName); // call either A or W API"),
 ('src/core/mormot.core.os.windows.inc', "      lib := Windows.LoadLibrary(libname);",
  "      lib := {$ifdef UNICODERTL}Windows.LoadLibraryW{$else}Windows.LoadLibrary{$endif}(libname);"),
 # PChar is PWideChar here, and the RTL FindResource takes PAnsiChar or AnsiString: the AnsiString overload was
 # picked and the ordinals of MAKEINTRESOURCE (the version resource) were read as strings, an access violation
 ('src/core/mormot.core.os.posix.inc',
  "  if PtrUInt(ResourceName) <= high(word) then\n    exit(system.FindResource(Instance, ResourceName, ResType));\n"
  "  UnicodeToUtf8(@tmp, SizeOf(tmp), ResourceName, StrLenW(ResourceName));\n  result := system.FindResource(Instance, @tmp, ResType);\n",
  "  {$ifdef UNICODERTL}\n  if PtrUInt(ResType) > high(word) then\n  begin\n    UnicodeToUtf8(@typ, SizeOf(typ), ResType, StrLenW(ResType));\n"
  "    ResType := @typ;\n  end;\n  {$endif UNICODERTL}\n  if PtrUInt(ResourceName) <= high(word) then\n"
  "    exit(system.FindResource(Instance, PAnsiChar(ResourceName), PAnsiChar(ResType)));\n"
  "  UnicodeToUtf8(@tmp, SizeOf(tmp), ResourceName, StrLenW(ResourceName));\n  result := system.FindResource(Instance, @tmp, PAnsiChar(ResType));\n"),
 ('src/core/mormot.core.os.posix.inc',
  "  tmp: TBuffer4K; // use RTL UTF-16 to UTF-8 conversion\nbegin // FPC resourcemanager.FindResourceFunc() expects PAnsiChar parameters\n",
  "  tmp: TBuffer4K; // use RTL UTF-16 to UTF-8 conversion\n  {$ifdef UNICODERTL}\n  typ: TBuffer4K;\n  {$endif UNICODERTL}\n"
  "begin // FPC resourcemanager.FindResourceFunc() expects PAnsiChar parameters\n"),
 # the Linux unit of the Unicode RTL is LinuxApi
 ('src/core/mormot.core.os.posix.inc', "  RedirectCode(@Linux.clock_gettime, @clock_gettime_c);",
  "  RedirectCode(@{$ifdef UNICODERTL}LinuxApi{$else}Linux{$endif}.clock_gettime, @clock_gettime_c);"),
]

# TaurusTLS (optional, --taurustls): Indy's IOHandler for OpenSSL 3, for TLS on the native server
TAURUSTLS_PATCHES = [
 # the Windows API of the FPC Unicode RTL is the Ansi one: the W functions by name
 ('TaurusTLSLoader.pas', "    LLength := GetModuleFileName(AHandle, PChar(LBuffer), Length(LBuffer));",
  "    LLength := {$IFDEF UNICODERTL}GetModuleFileNameW{$ELSE}GetModuleFileName{$ENDIF}(AHandle, PChar(LBuffer), Length(LBuffer));"),
 # FPC cannot initialize a typed constant with resourcestrings in Unicode mode (as IdStati of Indy): an AnsiString
 # field takes them (UTF-8, the code page MARS.FPC.Compat sets)
 ('TaurusTLS_Utils.pas', "    ErrCode : TIdC_LONG;\n    Msg : String;",
  "    ErrCode : TIdC_LONG;\n    Msg : {$IFDEF UNICODERTL}AnsiString{$ELSE}String{$ENDIF};"),
 # a qualified name in the code (the uses clause is converted): UnixType is UnixApi.Types
 ('TaurusTLS.pas', "  LTv: UnixType.TTimeVal;", "  LTv: {$IFDEF UNICODERTL}UnixApi.Types{$ELSE}UnixType{$ENDIF}.TTimeVal;"),
]

def rtl_names(fpc_src):
    """short unit name -> namespaced name, from utils/dotutils/known.txt of the FPC sources:
    "BaseUnix=*UnixApi.Base" (the full name) or "Classes=System" (the namespace of the short name)"""
    known = os.path.join(fpc_src, 'utils', 'dotutils', 'known.txt')
    if not os.path.isfile(known):
        sys.exit('not found: %s (the FPC trunk sources, see README.md)' % known)
    names = {}
    for line in open(known, encoding='latin-1'):
        short, _, full = line.strip().partition('=')
        if short and full:
            names[short.lower()] = full[1:] if full.startswith('*') else full + '.' + short
    return names

TOKEN = re.compile(r"\{[^}]*\}|\(\*.*?\*\)|//[^\n]*|'[^']*'|[A-Za-z_][\w.]*|;|.", re.S)

def full_uses(text, names):
    """the unit names in the uses clauses written in full; comments, directives and strings skipped.
    A uses clause may have conditional branches, each ending with ";" (Indy: {$IFDEF KYLIXCOMPAT}libc;{$ENDIF}
    {$IFDEF USE_BASEUNIX}Sockets, BaseUnix;{$ENDIF}): such a ";" ends the clause after the last branch"""
    out, in_uses, depth, base, ended = [], False, 0, 0, False
    for m in TOKEN.finditer(text):
        s = m.group(0)
        if s.startswith('{$'):
            d = s[2:].split(None, 1)[0].rstrip('}').upper() if len(s) > 3 else ''
            if d in ('IF', 'IFDEF', 'IFNDEF', 'IFOPT'):
                depth += 1
            elif d in ('ENDIF', 'IFEND'):
                depth -= 1
        if len(s) > 1 and (s[0] in "{/'" or s.startswith('(*')):
            out.append(s)
            continue
        if in_uses and ended and depth <= base and not s.isspace():
            in_uses = False  # the first token after the conditional branches
        if in_uses:
            if s == ';':
                if depth <= base:
                    in_uses = False
                else:
                    ended = True
            elif re.match(r'[A-Za-z_]', s) and s.lower() != 'in':
                s = names.get(s.lower(), s)
        elif s.lower() == 'uses':
            in_uses, base, ended = True, depth, False
        out.append(s)
    return ''.join(out)

assert full_uses("uses a, {$IFDEF X}b;{$ENDIF}{$IFDEF Y}c, d;{$ENDIF} var e: a;", {'a': 'N.a', 'c': 'N.c', 'e': 'N.e'}) \
    == "uses N.a, {$IFDEF X}b;{$ENDIF}{$IFDEF Y}N.c, d;{$ENDIF} var e: a;"

def read(p):
    return open(p, 'rb').read().decode('latin-1')

def write(p, t):
    os.chmod(p, os.stat(p).st_mode | stat.S_IWRITE)  # the Delphi sources are read-only
    open(p, 'wb').write(t.encode('latin-1'))

def patch(root, patches):
    for f, old, new in patches:
        p = os.path.join(root, f)
        t = read(p)
        nl = '\r\n' if '\r\n' in t else '\n'
        old, new = old.replace('\n', nl), new.replace('\n', nl)
        if t.count(old) != 1:
            sys.exit('patch failed (%d matches): %s: %r' % (t.count(old), f, old[:60]))
        write(p, t.replace(old, new))

def copy_sources(src_dirs, dest):
    for s in src_dirs:
        if not os.path.isdir(s):
            sys.exit('not found: ' + s)
    shutil.rmtree(dest, ignore_errors=True)
    for s, d in src_dirs.items():
        os.makedirs(d, exist_ok=True)
        for f in os.listdir(s):
            if f.lower().endswith(('.pas', '.inc')):
                shutil.copyfile(os.path.join(s, f), os.path.join(d, f))

def convert_all(root, names):
    for d, _, files in os.walk(root):
        for f in files:
            if f.lower().endswith(('.pas', '.inc')):
                p = os.path.join(d, f)
                t = read(p)
                n = full_uses(t, names)
                if n != t:
                    write(p, n)

def main():
    a = argparse.ArgumentParser(description='Prepares Indy and mORMot 2 for the FPC Unicode RTL')
    a.add_argument('--fpc-src', required=True, help='FPC trunk sources (for utils\\dotutils\\known.txt)')
    a.add_argument('--mormot', required=True, help='upstream mORMot 2 checkout (the commit vendored in ThirdParty\\mORMot2)')
    a.add_argument('--indy', default=r'C:\Program Files (x86)\Embarcadero\Studio\37.0\source\Indy10',
                   help='Indy10 sources (default: the copy shipped with Delphi 13)')
    a.add_argument('--taurustls', help='TaurusTLS checkout (optional: TLS with OpenSSL 3 on the native server)')
    a.add_argument('--out', default=os.path.join(HERE, 'lib'))
    o = a.parse_args()
    names = rtl_names(o.fpc_src)

    indy = os.path.join(o.out, 'indy')
    copy_sources({os.path.join(o.indy, s): indy for s in ('System', 'Core', 'Protocols')}, indy)
    convert_all(indy, names)
    patch(indy, INDY_PATCHES)
    print('Indy ready:', indy)

    mormot = os.path.join(o.out, 'mormot')
    src = os.path.join(o.mormot, 'src')
    copy_sources({src: os.path.join(mormot, 'src'),
                  **{os.path.join(src, s): os.path.join(mormot, 'src', s) for s in ('core', 'crypt', 'lib')}}, mormot)
    # the {$L ..\..\static\...} of src\core and src\crypt: the objects MARS ships (Delphi, x86_64 and aarch64 Linux)
    shutil.copytree(os.path.join(MARS, 'ThirdParty', 'mORMot2', 'static'), os.path.join(mormot, 'static'))
    convert_all(mormot, names)
    patch(mormot, MORMOT_PATCHES)
    print('mORMot ready:', mormot)

    taurustls = os.path.join(o.out, 'taurustls')
    shutil.rmtree(taurustls, ignore_errors=True)
    if o.taurustls:
        copy_sources({os.path.join(o.taurustls, 'Source'): taurustls}, taurustls)
        convert_all(taurustls, names)
        patch(taurustls, TAURUSTLS_PATCHES)
        print('TaurusTLS ready:', taurustls)

if __name__ == '__main__':
    main()
