(*
  Copyright 2026, MARS-Curiosity - REST Library

  Home: https://github.com/andrea-magni/MARS
*)

unit Utils.QRCode;

(* QR codes as SVG or PNG (from the MARS OTP demo). The PNG is written here
   with the RTL only (System.ZLib), so it works on every platform (Windows, Linux,
   macOS), without VCL or FMX. *)

interface

uses
  Classes, SysUtils
, DelphiZXIngQRCode;

type TImageFormat = (ifSVG, ifPNG);

function GenerateQRCode(
  const AFormat: TImageFormat;
  const AText: string;
  const AFGColor: string = '#000000';
  const ABGColor: string = '#ffffff';
  const ADesiredSize: Integer = 200;
  const AEncoding: TQRCodeEncoding = qrAuto; const AQuietZone: Integer = 4
): TMemoryStream;

function GenerateQRCode_SVG(
  const AText: string;
  const AFGColor: string = '#000000';
  const ABGColor: string = '#ffffff';
  const ADesiredSize: Integer = 200;
  const AEncoding: TQRCodeEncoding = qrAuto; const AQuietZone: Integer = 4
): string;

/// PNG, Base64-encoded: square, each module ADesiredSize / modules pixels
/// rounded up (at least ADesiredSize wide), 8-bit palette of the two colors.
function GenerateQRCode_PNGBase64(
  const AText: string;
  const AFGColor: string = '#000000';
  const ABGColor: string = '#ffffff';
  const ADesiredSize: Integer = 200;
  const AEncoding: TQRCodeEncoding = qrAuto; const AQuietZone: Integer = 4
): string;

implementation

uses
  System.Math, System.NetEncoding, System.ZLib;

function StreamToString(const AStream: TStream; const AEncoding: TEncoding = nil): string;
begin
  Result := '';
  if not Assigned(AStream) then
    Exit;
  var LEncoding := AEncoding;
  if not Assigned(LEncoding) then
    LEncoding := TEncoding.UTF8;

  AStream.Position := 0;
  var LBytes: TBytes := [];
  SetLength(LBytes, AStream.Size);
  AStream.Read(LBytes, AStream.Size);
  Result := LEncoding.GetString(LBytes);
end;

function GenerateQRCode_SVG(
  const AText: string;
  const AFGColor: string = '#000000';
  const ABGColor: string = '#ffffff';
  const ADesiredSize: Integer = 200;
  const AEncoding: TQRCodeEncoding = qrAuto; const AQuietZone: Integer = 4
): string;
begin
  var LQRCodeStream := GenerateQRCode(ifSVG, AText);
  try
    Result := StreamToString(LQRCodeStream, TEncoding.UTF8);
  finally
    LQRCodeStream.Free;
  end;
end;

function GenerateQRCode_PNGBase64(
  const AText: string;
  const AFGColor: string = '#000000';
  const ABGColor: string = '#ffffff';
  const ADesiredSize: Integer = 200;
  const AEncoding: TQRCodeEncoding = qrAuto; const AQuietZone: Integer = 4
): string;
begin
  var LQRCodeStream := GenerateQRCode(ifPNG, AText, AFGColor, ABGColor, ADesiredSize, AEncoding, AQuietZone);
  try
    var LBytes: TBytes;
    SetLength(LBytes, LQRCodeStream.Size);
    if LQRCodeStream.Size > 0 then
      Move(LQRCodeStream.Memory^, LBytes[0], LQRCodeStream.Size);
    var LBase64 := TBase64Encoding.Create(0); // no line breaks: also used in a data: URI
    try
      Result := LBase64.EncodeBytesToString(LBytes);
    finally
      LBase64.Free;
    end;
  finally
    LQRCodeStream.Free;
  end;
end;

// '#rrggbb' -> 3 bytes; anything else -> black
function ColorBytes(const AColor: string): TBytes;
begin
  var LHex := AColor.Substring(1);
  if (not AColor.StartsWith('#')) or (LHex.Length <> 6) then
    LHex := '000000';
  Result := [StrToIntDef('$' + LHex.Substring(0, 2), 0),
             StrToIntDef('$' + LHex.Substring(2, 2), 0),
             StrToIntDef('$' + LHex.Substring(4, 2), 0)];
end;

procedure WriteBigEndian(const AStream: TStream; const AValue: UInt32);
begin
  var LBytes: TBytes := [Byte(AValue shr 24), Byte(AValue shr 16), Byte(AValue shr 8), Byte(AValue)];
  AStream.Write(LBytes, 4);
end;

// one PNG chunk: length, type, data, CRC-32 of type + data
procedure WriteChunk(const AStream: TStream; const AType: AnsiString; const AData: TBytes);
begin
  var LTypeAndData: TBytes;
  SetLength(LTypeAndData, 4 + Length(AData));
  Move(AType[1], LTypeAndData[0], 4);
  if Length(AData) > 0 then
    Move(AData[0], LTypeAndData[4], Length(AData));
  WriteBigEndian(AStream, Length(AData));
  AStream.Write(LTypeAndData, Length(LTypeAndData));
  WriteBigEndian(AStream, crc32(0, @LTypeAndData[0], Length(LTypeAndData)));
end;

// PNG of the code: palette index 0 = background, 1 = foreground; each module
// ACellSize x ACellSize pixels (whole pixels: sharp edges for the camera).
procedure ExportToPNG(const AQRCode: TDelphiZXingQRCode; const ACellSize: Integer;
  const AFGColor, ABGColor: string; const AStream: TStream);
const
  SIGNATURE: array[0..7] of Byte = ($89, $50, $4E, $47, $0D, $0A, $1A, $0A);
begin
  const LWidth = AQRCode.Columns * ACellSize;
  const LHeight = AQRCode.Rows * ACellSize;
  AStream.Write(SIGNATURE, Length(SIGNATURE));

  var LHeader := TMemoryStream.Create;
  try
    WriteBigEndian(LHeader, LWidth);
    WriteBigEndian(LHeader, LHeight);
    var LRest: TBytes := [8, 3, 0, 0, 0]; // 8 bit, palette, deflate, no filter, no interlace
    LHeader.Write(LRest, Length(LRest));
    var LIHDR: TBytes;
    SetLength(LIHDR, LHeader.Size);
    Move(LHeader.Memory^, LIHDR[0], LHeader.Size);
    WriteChunk(AStream, 'IHDR', LIHDR);
  finally
    LHeader.Free;
  end;

  WriteChunk(AStream, 'PLTE', ColorBytes(ABGColor) + ColorBytes(AFGColor));

  // scanlines: filter byte 0, then one palette index per pixel
  var LRaw: TBytes;
  SetLength(LRaw, LHeight * (1 + LWidth));
  var LPos := 0;
  for var LY := 0 to LHeight - 1 do
  begin
    LRaw[LPos] := 0;
    Inc(LPos);
    for var LX := 0 to LWidth - 1 do
    begin
      LRaw[LPos] := Ord(AQRCode.IsBlack[LY div ACellSize, LX div ACellSize]);
      Inc(LPos);
    end;
  end;
  var LDeflated: TBytes;
  ZCompress(LRaw, LDeflated, zcMax);
  WriteChunk(AStream, 'IDAT', LDeflated);
  WriteChunk(AStream, 'IEND', []);
end;

function ExportToSVG(
  const AQRCode: TDelphiZXingQRCode;
  const ACellSize: Integer = 10;
  const AFGColor: string = 'black';
  const ABGColor: string = 'white';
  const ATransparentBackground: Boolean = False
): string;
begin
  if (AQRCode.Rows = 0) or (AQRCode.Columns = 0) then
    Exit('');

  const LWidth  = AQRCode.Columns * ACellSize;
  const LHeight = AQRCode.Rows * ACellSize;

  var LBuilder := TStringBuilder.Create;
  try
    LBuilder.AppendLine(
      Format(
        '<svg xmlns="http://www.w3.org/2000/svg" width="%d" height="%d" viewBox="0 0 %d %d">'
      , [LWidth, LHeight, LWidth, LHeight]
      )
    );

    // Disegna sfondo solo se NON trasparente
    if not ATransparentBackground then
      LBuilder.AppendLine(
        Format(
          '<rect width="100%%" height="100%%" fill="%s"/>'
        , [ABGColor]
        )
      );

    for var LRow := 0 to AQRCode.Rows - 1 do
      for var LCol := 0 to AQRCode.Columns - 1 do
        if AQRCode.IsBlack[LRow, LCol] then
          LBuilder.AppendFormat(
            '<rect x="%d" y="%d" width="%d" height="%d" fill="%s"/>'
          , [
              LCol * ACellSize, LRow * ACellSize,
              ACellSize, ACellSize,
              AFGColor
            ]
          );

    LBuilder.AppendLine('</svg>');

    Result := LBuilder.ToString;
  finally
    LBuilder.Free;
  end;
end;

function GenerateQRCode(
  const AFormat: TImageFormat;
  const AText: string;
  const AFGColor, ABGColor: string;
  const ADesiredSize: Integer;
  const AEncoding: TQRCodeEncoding; const AQuietZone: Integer
): TMemoryStream;
var
  LQRCode: TDelphiZXingQRCode;
begin
  LQRCode := TDelphiZXingQRCode.Create;
  try
    LQRCode.Data := AText;
    LQRCode.Encoding := AEncoding;
    LQRCode.QuietZone := AQuietZone;

    Result := TMemoryStream.Create;
    try
      case AFormat of
        ifSVG:
        begin
          const LCellSize = Trunc(ADesiredSize / LQRCode.Columns);
          var LSVG := ExportToSVG(LQRCode, LCellSize, AFGColor, ABGColor);
          var LBytes := TEncoding.UTF8.GetBytes(LSVG);
          Result.Write(LBytes, Length(LBytes));
        end;
        ifPNG:
          ExportToPNG(LQRCode, Max(1, Ceil(ADesiredSize / LQRCode.Columns)), AFGColor, ABGColor, Result);
      end;
    except
      Result.Free;
      raise;
    end;
  finally
    LQRCode.Free;
  end;
end;

end.
