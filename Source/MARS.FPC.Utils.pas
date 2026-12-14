(*
  Copyright 2025, MARS-Curiosity library

  Home: https://github.com/andrea-magni/MARS
*)
unit MARS.FPC.Utils;

// Free Pascal only: the bodies of functions of MARS.Core.Utils that FPC needs written differently,
// where its RTL has no counterpart (System.ZLib with WindowBits, TNetEncoding.URL.EncodeForm) or
// a broken one (THTMLEncoding). MARS.Core.Utils calls them: use the functions of MARS.Core.Utils.

{$I MARS.inc}

{$IFNDEF FPC}
  {$MESSAGE ERROR 'MARS.FPC.Utils is for Free Pascal: with Delphi MARS.Core.Utils has it all'}
{$ENDIF}

interface

uses
  System.Classes;

procedure ZipStream(const ASource: TStream; const ADest: TStream; const WindowBits: Integer = 15);
procedure UnzipStream(const ASource: TStream; const ADest: TStream; const WindowBits: Integer = 15);
function HTMLEncode(const AValue: string): string;
function URLEncodeForm(const AValue: string): string;

implementation

uses
  System.SysUtils, System.ZLib.Zstream, System.ZLib.Paszlib
, MARS.Core.Utils;

// paszlib, with the WindowBits of System.ZLib of Delphi: 8..15 zlib, -8..-15 raw deflate, 24..31 gzip.
// paszlib has no gzip in memory: its header and trailer are written and read here
const
  GZIP_HEADER: array[0..9] of Byte = ($1F, $8B, 8, 0, 0, 0, 0, 0, 0, $FF); // deflate, no flags, unknown OS

procedure CheckWindowBits(const AWindowBits: Integer);
begin
  if not ((Abs(AWindowBits) in [8..15]) or (AWindowBits in [24..31])) then
    raise ENotSupportedException.CreateFmt('WindowBits %d: 8..15 (zlib), -8..-15 (raw), 24..31 (gzip)', [AWindowBits]);
end;

procedure ZipStream(const ASource: TStream; const ADest: TStream; const WindowBits: Integer = 15);
var
  LBytes: TBytes;
  LZipStream: TCompressionStream;
  LTrailer: array[0..1] of Cardinal;
begin
  Assert(Assigned(ASource));
  Assert(Assigned(ADest));
  CheckWindowBits(WindowBits);

  LBytes := StreamToBytes(ASource);
  if WindowBits > 15 then
    ADest.WriteBuffer(GZIP_HEADER, SizeOf(GZIP_HEADER));
  LZipStream := TCompressionStream.Create(cldefault, ADest, (WindowBits < 0) or (WindowBits > 15));
  try
    if Length(LBytes) > 0 then
      LZipStream.WriteBuffer(LBytes[0], Length(LBytes));
  finally
    LZipStream.Free;
  end;
  if WindowBits > 15 then
  begin
    LTrailer[0] := NtoLE(crc32(0, PAnsiChar(Pointer(LBytes)), Length(LBytes)));
    LTrailer[1] := NtoLE(Cardinal(Length(LBytes)));
    ADest.WriteBuffer(LTrailer, SizeOf(LTrailer));
  end;
end;

// shortcut: the trailer of gzip (CRC32 and length) is not checked, check it when a corrupted body must be refused
procedure UnzipStream(const ASource: TStream; const ADest: TStream; const WindowBits: Integer = 15);
var
  LHeader: array[0..9] of Byte;
  LExtraLength: Word;
  LByte: Byte;
  LZipStream: TDecompressionStream;
  LBuffer: TBytes;
  LRead: Integer;
begin
  Assert(Assigned(ASource));
  Assert(Assigned(ADest));
  CheckWindowBits(WindowBits);

  ASource.Position := 0;
  if WindowBits > 15 then
  begin
    ASource.ReadBuffer(LHeader, SizeOf(LHeader));
    if (LHeader[0] <> $1F) or (LHeader[1] <> $8B) or (LHeader[2] <> 8) then
      raise Exception.Create('Not a gzip stream');
    if LHeader[3] and 4 <> 0 then // FEXTRA
    begin
      ASource.ReadBuffer(LExtraLength, SizeOf(LExtraLength));
      ASource.Seek(LEtoN(LExtraLength), soCurrent);
    end;
    if LHeader[3] and 8 <> 0 then // FNAME, zero-terminated
      repeat ASource.ReadBuffer(LByte, 1) until LByte = 0;
    if LHeader[3] and 16 <> 0 then // FCOMMENT, zero-terminated
      repeat ASource.ReadBuffer(LByte, 1) until LByte = 0;
    if LHeader[3] and 2 <> 0 then // FHCRC
      ASource.Seek(2, soCurrent);
  end;

  LZipStream := TDecompressionStream.Create(ASource, (WindowBits < 0) or (WindowBits > 15));
  try
    SetLength(LBuffer, 64 * 1024);
    repeat
      LRead := LZipStream.Read(LBuffer[0], Length(LBuffer));
      if LRead > 0 then
        ADest.WriteBuffer(LBuffer[0], LRead);
    until LRead <= 0;
  finally
    LZipStream.Free;
  end;
end;

function HTMLEncode(const AValue: string): string;
begin
  // THTMLEncoding of FPC copies the UTF-16 entities as bytes: "& a m" (a bug to report)
  Result := AValue.Replace('&', '&amp;').Replace('<', '&lt;').Replace('>', '&gt;').Replace('"', '&quot;');
end;

function URLEncodeForm(const AValue: string): string;
var
  LByte: Byte;
begin
  // the rules of EncodeForm of Delphi (FPC has none): letters, digits and -._* as they are,
  // spaces as +, any other byte of the UTF-8 text as %XX
  Result := '';
  for LByte in TEncoding.UTF8.GetBytes(AValue) do
    if Chr(LByte) in ['A'..'Z', 'a'..'z', '0'..'9', '-', '.', '_', '*'] then
      Result := Result + Chr(LByte)
    else if LByte = Ord(' ') then
      Result := Result + '+'
    else
      Result := Result + '%' + IntToHex(LByte, 2);
end;

end.
