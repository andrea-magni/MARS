(*
  Copyright 2025, MARS-Curiosity library

  Home: https://github.com/andrea-magni/MARS
*)
unit MARS.Core.Utils;

{$I MARS.inc}

interface

uses
  System.SysUtils, System.Classes, System.Rtti, System.SyncObjs, System.Math, System.Generics.Collections, System.DateUtils
, System.JSON
, MARS.Core.JSON
, MARS.Core.RequestAndResponse.Interfaces
;

type
  TStringCompareFunc = reference to function (const AString1, AString2: string): Boolean;
  // an alias, the same type as TArray<string> (FPC: a helper cannot name a specialization)
  TMARSStringArray = TArray<string>;
  TStringArrayHelper = record helper for TMARSStringArray
    function RemoveDuplicates: TArray<string>;
    function StartsWith(const AArray: TArray<string>; const AIgnoreCase: Boolean): Boolean; overload;
    function StartsWith(const AArray: TArray<string>; const ACompareFunc: TStringCompareFunc): Boolean; overload;
    function SubArray(const AStartIndex: Integer): TArray<string>; overload;
    function SubArray(const AStartIndex: Integer; const ACount: Integer): TArray<string>; overload;
    function Contains(const AString: string): Boolean;
  end;

  TFormParamFile = record
    FieldName: string;
    FileName: string;
    Bytes: TBytes;
    ContentType: string;
    procedure Clear;
    constructor CreateFromRequest(const ARequest: IMARSRequest; const AFieldName: string); overload;
    constructor CreateFromRequest(const ARequest: IMARSRequest; const AFileIndex: Integer); overload;
    constructor Create(const AFieldName: string; const AFileName: string; const ABytes: TBytes; const AContentType: string);
    function ToString: string;
  end;

  TFormParam = record
    FieldName: string;
    Value: TValue;
    function IsFile: Boolean;
    function AsFile: TFormParamFile;
    procedure Clear;
    constructor CreateFromRequest(const ARequest: IMARSRequest; const AFieldName: string); overload;
    constructor CreateFromRequest(const ARequest: IMARSRequest; const AFileIndex: Integer); overload;
    constructor Create(const AFieldName: string; const AValue: TValue);
    constructor CreateFile(const AFieldName: string; const AFileName: string; const ABytes: TBytes = nil; const AContentType: string = '');
    function ToString: string; overload;
    class function ToString(const AArray: TArray<TFormParam>): string; overload; static;
  end;

  TDump = class
  public
    class procedure Request(const ARequest: IMARSRequest; const AFileName: string); overload; virtual;
  end;


  function CreateCompactGuidStr: string;
  // ABytes random bytes (system GUID generator) as lower-case hex, e.g. for JWT.Secret
  function GenerateRandomSecret(const ABytes: Integer = 32): string;
  // base64url (RFC 4648 §5, padding optional, as in JWT parts) to UTF-8 text
  function Base64UrlDecodeToString(const AValue: string): string;
  // &, <, >, " as HTML entities (TNetEncoding.HTML.Encode)
  function HTMLEncode(const AValue: string): string;
  // application/x-www-form-urlencoded, UTF-8 (TNetEncoding.URL.EncodeForm)
  function URLEncodeForm(const AValue: string): string;

  function BooleanToTJSON(AValue: Boolean): TJSONValue;

  function SmartConcat(const AArgs: array of string; const ADelimiter: string = ',';
    const AAvoidDuplicateDelimiter: Boolean = True; const ATrim: Boolean = True;
    const ACaseInsensitive: Boolean = True): string;

  function StringFallback(const AStrings: TArray<string>; const ADefault: string = ''): string;

  // The value of a Set-Cookie header (RFC 6265): Path, Domain, Expires (GMT) and Max-Age
  // (0 when AExpiration is past: the browser deletes the cookie; none when AExpiration is 0, a
  // session cookie), Secure, HttpOnly, SameSite (None makes the cookie Secure too). Raises
  // EArgumentException for a name, value, path or domain with characters a cookie cannot carry.
  function SetCookieHeaderValue(const AName, AValue, ADomain, APath: string;
    const AExpiration: TDateTime; const ASecure, AHttpOnly: Boolean;
    const ASameSite: TMARSCookieSameSite = TMARSCookieSameSite.Unspecified): string;

  function EnsurePrefix(const AString, APrefix: string; const AIgnoreCase: Boolean = True): string;
  function EnsureSuffix(const AString, ASuffix: string; const AIgnoreCase: Boolean = True): string;

  function StringArrayToString(const AArray: TArray<string>; const ADelimiter: string = ','): string;

  function StreamToJSONValue(const AStream: TStream; const AEncoding: TEncoding = nil): TJSONValue;
  procedure JSONValueToStream(const AValue: TJSONValue; const ADestStream: TStream; const AEncoding: TEncoding = nil);
  function StreamToString(const AStream: TStream; const AEncoding: TEncoding = nil): string;
  procedure StringToStream(const AStream: TStream; const AString: string; const AEncoding: TEncoding = nil);
  procedure CopyStream(ASourceStream, ADestStream: TStream;
    AOverWriteDest: Boolean = True; AThenResetDestPosition: Boolean = True);


  // DateToISO8601 of the RTL, but a local time that does not exist (in the gap of a change to
  // daylight saving time, i.e. midnight where it starts at midnight) takes the offset before the
  // change instead of raising ELocalTimeInvalid. ATimeZone: nil for TTimeZone.Local.
  // The current time as UTC, from the clock of the system: no conversion from the local time,
  // which is ambiguous (or does not exist) around the daylight saving changes
  function MARSNowUTC: TDateTime;

  function MARSDateToISO8601(const ADate: TDateTime; const AInputIsUTC: Boolean;
    const ATimeZone: TTimeZone = nil): string;

  function DateToJSON(const ADate: TDateTime): string; overload;
  function DateToJSON(const ADate: TDateTime; const AOptions: TMARSJSONSerializationOptions): string; overload;

  function JSONToDate(const ADate: string; const ADefault: TDateTime = 0.0): TDateTime; overload;
  function JSONToDate(const ADate: string; const AOptions: TMARSJSONSerializationOptions; const ADefault: TDateTime = 0.0): TDateTime; overload;

  // TDate values: calendar dates, "2026-10-19" (OpenAPI format: date), no time zone involved;
  // as DateToJSON when AOptions.TDateAsDate is False
  function DateOnlyToJSON(const ADate: TDate; const AOptions: TMARSJSONSerializationOptions): string;
  // "2026-10-19" as that day, or a date and time (as JSONToDate) as its day
  function JSONToDateOnly(const ADate: string; const AOptions: TMARSJSONSerializationOptions; const ADefault: TDate = 0.0): TDate;
  // "YYYY-MM-DD" only (RFC 3339 full-date)
  function TryISO8601ToDateOnly(const ADate: string; out AValue: TDate): Boolean;

  function IsMask(const AString: string): Boolean;
  function MatchesMask(const AString, AMask: string): Boolean;

  function GuessTValueFromString(const AString: string): TValue; overload;
  function GuessTValueFromString(const AString: string; const AOptions: TMARSJSONSerializationOptions): TValue; overload;
  function TValueToString(const AValue: TValue; const ARecursion: Integer = 0): string;

  procedure ZipStream(const ASource: TStream; const ADest: TStream; const WindowBits: Integer = 15);
  procedure UnzipStream(const ASource: TStream; const ADest: TStream; const WindowBits: Integer = 15);
  function StreamToBase64(const AStream: TStream): string;
  procedure Base64ToStream(const ABase64: string; const ADestStream: TStream);

  function StreamToBytes(const ASource: TStream): TBytes;

  function GetEncodingName(const AEncoding: TEncoding): string;

implementation

uses
  System.TypInfo
  , System.StrUtils, {$IFDEF FPC}System.Masks.FP{$ELSE}System.Masks{$ENDIF}, System.TimeSpan
{$IFDEF MSWINDOWS}, Winapi.Windows{$ENDIF}
{$IFDEF POSIX}, Posix.SysTime{$ENDIF}
{$IFDEF MARS_ZLIB}, System.ZLib {$ENDIF}
{$IFDEF FPC}, System.ZLib.Zstream, System.ZLib.Paszlib {$ENDIF}
{$IFDEF MARS_ZIP}, System.Zip {$ENDIF}
  , System.NetEncoding
;

function MARSNowUTC: TDateTime;
{$IF DEFINED(MSWINDOWS)}
var
  LSystemTime: TSystemTime;
begin
  GetSystemTime(LSystemTime);
  Result := SystemTimeToDateTime(LSystemTime);
end;
{$ELSEIF DEFINED(FPC)}
begin
  Result := NowUTC; // FPC defines UNIX, not POSIX: no Posix.SysTime
end;
{$ELSE}
var
  LTime: timeval;
begin
  gettimeofday(LTime, nil);
  Result := IncMilliSecond(UnixToDateTime(LTime.tv_sec, True), LTime.tv_usec div 1000);
end;
{$IFEND}

function SetCookieHeaderValue(const AName, AValue, ADomain, APath: string;
  const AExpiration: TDateTime; const ASecure, AHttpOnly: Boolean;
  const ASameSite: TMARSCookieSameSite): string;

  // RFC 6265: token (name), cookie-octet (value), av-value (path, domain)
  function IsToken(const AText: string): Boolean;
  var
    LChar: Char;
  begin
    Result := AText <> '';
    for LChar in AText do
      if (LChar <= ' ') or (LChar >= #127)
        or CharInSet(LChar, ['(', ')', '<', '>', '@', ',', ';', ':', '\', '"', '/', '[', ']', '?', '=', '{', '}'])
      then
        Exit(False);
  end;

  function IsCookieValue(const AText: string): Boolean;
  var
    LChar: Char;
  begin
    Result := True;
    for LChar in AText do
      if (LChar <= ' ') or (LChar >= #127) or CharInSet(LChar, ['"', ',', ';', '\']) then
        Exit(False);
  end;

  function IsAttributeValue(const AText: string): Boolean;
  var
    LChar: Char;
  begin
    Result := True;
    for LChar in AText do
      if (LChar < ' ') or (LChar >= #127) or (LChar = ';') then
        Exit(False);
  end;

begin
  if not IsToken(AName) then
    raise EArgumentException.CreateFmt('Invalid cookie name: %s', [AName]);
  if not IsCookieValue(AValue) then
    raise EArgumentException.CreateFmt('Invalid value for cookie %s', [AName]);
  if not IsAttributeValue(APath) then
    raise EArgumentException.CreateFmt('Invalid path for cookie %s: %s', [AName, APath]);
  if not IsAttributeValue(ADomain) then
    raise EArgumentException.CreateFmt('Invalid domain for cookie %s: %s', [AName, ADomain]);

  Result := AName + '=' + AValue;
  if APath <> '' then
    Result := Result + '; Path=' + APath;
  if ADomain <> '' then
    Result := Result + '; Domain=' + ADomain;
  if AExpiration <> 0 then
  begin
    Result := Result + '; Expires=' + FormatDateTime('ddd, dd mmm yyyy hh":"nn":"ss "GMT"'
      , TTimeZone.Local.ToUniversalTime(AExpiration), TFormatSettings.Invariant);
    if AExpiration > Now then
      Result := Result + '; Max-Age=' + SecondsBetween(Now, AExpiration).ToString
    else
      Result := Result + '; Max-Age=0';
  end;
  if ASecure or (ASameSite = TMARSCookieSameSite.None) then
    Result := Result + '; Secure';
  if AHttpOnly then
    Result := Result + '; HttpOnly';
  if ASameSite <> TMARSCookieSameSite.Unspecified then
    Result := Result + '; SameSite=' + CookieSameSiteToString(ASameSite);
end;

function StringFallback(const AStrings: TArray<string>; const ADefault: string = ''): string;
var
  LIndex: Integer;
begin
  Result := '';

  for LIndex := 0 to Length(AStrings)-1 do
  begin
    Result := AStrings[LIndex];
    if Result <> '' then
      Break;
  end;

  if Result = '' then
    Result := ADefault;
end;

function GetEncodingName(const AEncoding: TEncoding): string;
begin
  Result := '';

  // IANA charset names (ANSI and Default have none, being system dependent)
  if AEncoding = TEncoding.ANSI then Result := 'ANSI'
  else if AEncoding = TEncoding.ASCII then Result := 'us-ascii'
  else if AEncoding = TEncoding.BigEndianUnicode then Result := 'utf-16be'
  else if AEncoding = TEncoding.Unicode then Result := 'utf-16le'
  else if AEncoding = TEncoding.UTF7 then Result := 'utf-7'
  else if AEncoding = TEncoding.UTF8 then Result := 'utf-8'
  else if AEncoding = TEncoding.Default then Result := 'Default';
end;


function StreamToBytes(const ASource: TStream): TBytes;
begin
  SetLength(Result, ASource.Size);
  ASource.Position := 0;
  if ASource.Read(Result, ASource.Size) <> ASource.Size then
    raise Exception.Create('Unable to copy all content to TBytes');
end;


{$IFDEF FPC}
// FPC: paszlib, with the WindowBits of System.ZLib of Delphi: 8..15 zlib, -8..-15 raw deflate, 24..31 gzip.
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
{$ELSE}
procedure ZipStream(const ASource: TStream; const ADest: TStream; const WindowBits: Integer = 15);
{$IFDEF MARS_ZLIB}
var
  LZipStream: TZCompressionStream;
{$ENDIF}
begin
{$IFDEF MARS_ZLIB}
  Assert(Assigned(ASource));
  Assert(Assigned(ADest));

  LZipStream := TZCompressionStream.Create(ADest, TZCompressionLevel.zcDefault, WindowBits);
  try
    ASource.Position := 0;
    LZipStream.CopyFrom(ASource, ASource.Size);
  finally
    LZipStream.Free;
  end;
{$ENDIF}
end;

procedure UnzipStream(const ASource: TStream; const ADest: TStream; const WindowBits: Integer = 15);
{$IFDEF MARS_ZLIB}
var
  LZipStream: TZDecompressionStream;
{$ENDIF}
begin
{$IFDEF MARS_ZLIB}
  Assert(Assigned(ASource));
  Assert(Assigned(ADest));

  // before creating the stream: it starts from the position of the source
  ASource.Position := 0;
  LZipStream := TZDecompressionStream.Create(ASource, WindowBits);
  try
    ADest.CopyFrom(LZipStream, LZipStream.Size);
  finally
    LZipStream.Free;
  end;
{$ENDIF}
end;
{$ENDIF}

// through bytes: the stream overloads of TNetEncoding.Base64 raise an access violation on Linux64 (#375)
function StreamToBase64(const AStream: TStream): string;
begin
  Assert(Assigned(AStream));
  Result := TNetEncoding.Base64.EncodeBytesToString(StreamToBytes(AStream));
end;

procedure Base64ToStream(const ABase64: string; const ADestStream: TStream);
var
  LBytes: TBytes;
begin
  Assert(Assigned(ADestStream));
  LBytes := TNetEncoding.Base64.DecodeStringToBytes(ABase64);
  ADestStream.Size := 0;
  ADestStream.WriteBuffer(LBytes, Length(LBytes));
end;

function GuessTValueFromString(const AString: string): TValue;
begin
  Result := GuessTValueFromString(AString, DefaultMARSJSONSerializationOptions);
end;

function GuessTValueFromString(const AString: string; const AOptions: TMARSJSONSerializationOptions): TValue;
var
  LValueInteger, LDummy: Integer;
  LValueDouble: Double;
  LValueBool: Boolean;
  LValueInt64: Int64;
  LValueDateTime: TDateTime;
begin
  if AString = '' then
    Result := TValue.Empty
  else begin
    if Integer.TryParse(AString, LValueInteger)then
      Result := LValueInteger
    else if TryStrToInt64(AString, LValueInt64) then
      Result := LValueInt64
    else if TryStrToFloat(AString, LValueDouble) then
      Result := LValueDouble
    else if TryStrToFloat(AString, LValueDouble, TFormatSettings.Invariant) then
      Result := LValueDouble
    else if TryStrToBool(AString, LValueBool) then
      Result := LValueBool
    else if (AString.CountChar('-') >= 2) and Integer.TryParse(AString.SubString(0, 4), LDummy)
{$IFDEF MARS_JSON_LEGACY}
      and TryISO8601ToDate(AString.DeQuotedString('"'), LValueDateTime, joDateIsUTC in AOptions)
{$ELSE}
      and TryISO8601ToDate(AString.DeQuotedString('"'), LValueDateTime, AOptions.DateIsUTC)
{$ENDIF}

    then
      Result := TValue.From<TDateTime>(LValueDateTime)
    else
      Result := AString;
  end;
end;

function TValueToString(const AValue: TValue; const ARecursion: Integer = 0): string;
var
  LIndex: Integer;
  LElement: TValue;
  LRecordType: TRttiRecordType;
  LField: TRttiField;
begin
  Result := '';

  if AValue.IsArray then
  begin
    Result := '';
    for LIndex := 0 to AValue.GetArrayLength-1 do
    begin
      LElement := AValue.GetArrayElement(LIndex);
      if Result <> '' then
        Result := Result + ', ';
      Result := Result  + TValueToString(LElement, ARecursion);
    end;
    Result := '[' + Result + ']';
  end
  else if AValue.Kind in [tkRecord{$ifdef Delphi11Alexandria_UP}, tkMRecord{$endif}] then
  begin
    LRecordType := TRttiContext.Create.GetType(AValue.TypeInfo) as TRttiRecordType;

    Result := '';
    for LField in LRecordType.GetFields do
    begin
      if Result <> '' then
        Result := Result +  ', ';
      Result := Result + LField.Name + ': ' + TValueToString( LField.GetValue(AValue.GetReferenceToRawData), ARecursion + 1 );
    end;
    Result := '(' + Result + ')';
  end
  else if (AValue.Kind in [tkString, tkUString, tkChar, tkWideChar, tkLString, tkWString]) then
    Result := AValue.AsString
  else if (AValue.IsType<Boolean>) then
    Result := BoolToStr(AValue.AsType<Boolean>, True)
  else if AValue.TypeInfo = TypeInfo(TDateTime) then
    Result := DateToJSON(AValue.AsType<TDateTime>)
  else if AValue.TypeInfo = TypeInfo(TDate) then
    Result := DateOnlyToJSON(AValue.AsType<TDate>, DefaultMARSJSONSerializationOptions)
  else if AValue.TypeInfo = TypeInfo(TTime) then
    Result := DateToJSON(AValue.AsType<TTime>)

  else if (AValue.Kind in [tkInt64]) then
    Result := IntToStr(AValue.AsType<Int64>)
  else if (AValue.Kind in [tkInteger]) then
    Result := IntToStr(AValue.AsType<Integer>)

  else if (AValue.Kind in [tkFloat]) then
    Result := FormatFloat('0.00000000', AValue.AsType<Double>)
  else
    Result := AValue.ToString;
end;

function StreamToString(const AStream: TStream; const AEncoding: TEncoding = nil): string;
var
  LBytes: TBytes;
  LEncoding: TEncoding;
begin
  Result := '';
  if not Assigned(AStream) then
    Exit;
  LEncoding := AEncoding;
  if not Assigned(LEncoding) then
    LEncoding := TEncoding.UTF8;

  AStream.Position := 0;
  SetLength(LBytes, AStream.Size);
  AStream.Read(LBytes, AStream.Size);
  Result := LEncoding.GetString(LBytes);
end;

procedure StringToStream(const AStream: TStream; const AString: string; const AEncoding: TEncoding = nil);
var
  LEncoding: TEncoding;
  LBytes: TBytes;
begin
  if not Assigned(AStream) then
    Exit;

  LEncoding := AEncoding;
  if not Assigned(LEncoding) then
    LEncoding := TEncoding.UTF8;

  LBytes := LEncoding.GetBytes(AString);
  AStream.Size := 0;
  AStream.Write(LBytes, Length(LBytes));
end;

function IsMask(const AString: string): Boolean;
begin

  Result := ContainsStr(AString, '*') // wildcard
    or ContainsStr(AString, '?') // jolly
    or (ContainsStr(AString, '[') and ContainsStr(AString, ']')); // range
end;

function MatchesMask(const AString, AMask: string): Boolean;
begin
  Result := {$IFDEF FPC}System.Masks.FP{$ELSE}System.Masks{$ENDIF}.MatchesMask(AString, AMask);
end;


function MARSDateToISO8601(const ADate: TDateTime; const AInputIsUTC: Boolean;
  const ATimeZone: TTimeZone): string;
var
  LTimeZone: TTimeZone;
  LProbe: TDateTime;
  LOffset, LTries: Integer;
begin
  Result := DateToISO8601(ADate, True);
  if AInputIsUTC then
    Exit;

  LTimeZone := ATimeZone;
  if not Assigned(LTimeZone) then
    LTimeZone := TTimeZone.Local;
  // a local time in a gap: the offset of the time before the gap (no gap is longer than a few hours)
  LProbe := ADate;
  LTries := 0;
  while (LTimeZone.GetLocalTimeType(LProbe) = lttInvalid) and (LTries < 12) do
  begin
    LProbe := IncMinute(LProbe, -30);
    Inc(LTries);
  end;
  LOffset := Trunc(LTimeZone.GetUtcOffset(LProbe).TotalMinutes);
  if LOffset <> 0 then
    // the Z replaced by the offset, as the RTL does
    Result := Format('%s%s%.2d:%.2d', [Result.Substring(0, Result.Length - 1),
      IfThen(LOffset < 0, '-', '+'), Abs(LOffset) div MinsPerHour, Abs(LOffset) mod MinsPerHour]);
end;

function DateToJSON(const ADate: TDateTime): string;
begin
  Result := DateToJSON(ADate, DefaultMARSJSONSerializationOptions);
end;

function DateToJSON(const ADate: TDateTime; const AOptions: TMARSJSONSerializationOptions): string;
begin
  Result := '';
{$IFDEF MARS_JSON_LEGACY}
  if ADate <> 0 then
    Result := MARSDateToISO8601(ADate, joDateIsUTC in AOptions);
{$ELSE}
  if (ADate <> 0) or not AOptions.ZeroDateAsEmpty then
    Result := MARSDateToISO8601(ADate, AOptions.DateIsUTC);
{$ENDIF}
end;

function JSONToDate(const ADate: string; const ADefault: TDateTime = 0.0): TDateTime;
begin
  Result := JSONToDate(ADate, DefaultMARSJSONSerializationOptions, ADefault);
end;

function JSONToDate(const ADate: string; const AOptions: TMARSJSONSerializationOptions; const ADefault: TDateTime = 0.0): TDateTime;
var
  LDateOnly: TDate;
begin
  Result := ADefault;
  // a calendar date ("2026-10-19", i.e. a TDate) has no time zone: midnight of that day
  if TryISO8601ToDateOnly(ADate, LDateOnly) then
    Exit(LDateOnly);
  if ADate<>'' then
{$IFDEF MARS_JSON_LEGACY}
    Result := ISO8601ToDate(ADate, joDateIsUTC in AOptions);
{$ELSE}
    Result := ISO8601ToDate(ADate, AOptions.DateIsUTC);
{$ENDIF}

end;

function DateOnlyToJSON(const ADate: TDate; const AOptions: TMARSJSONSerializationOptions): string;
begin
{$IFDEF MARS_JSON_LEGACY}
  Result := DateToJSON(ADate, AOptions);
{$ELSE}
  if not AOptions.TDateAsDate then
    Exit(DateToJSON(ADate, AOptions));

  Result := '';
  if (ADate <> 0) or not AOptions.ZeroDateAsEmpty then
    Result := FormatDateTime('yyyy"-"mm"-"dd', ADate);
{$ENDIF}
end;

function TryISO8601ToDateOnly(const ADate: string; out AValue: TDate): Boolean;
var
  LIndex: Integer;
  LDate: TDateTime;
begin
  Result := False;
  if (ADate.Length <> 10) or (ADate.Chars[4] <> '-') or (ADate.Chars[7] <> '-') then
    Exit;
  for LIndex := 0 to 9 do
    if not (LIndex in [4, 7]) and not CharInSet(ADate.Chars[LIndex], ['0'..'9']) then
      Exit;
  Result := TryEncodeDate(ADate.Substring(0, 4).ToInteger, ADate.Substring(5, 2).ToInteger
    , ADate.Substring(8, 2).ToInteger, LDate);
  if Result then
    AValue := LDate;
end;

function JSONToDateOnly(const ADate: string; const AOptions: TMARSJSONSerializationOptions; const ADefault: TDate = 0.0): TDate;
begin
  Result := ADefault;
  if ADate = '' then
    Exit;
  // a calendar date is that day everywhere: no conversion between time zones
  if not TryISO8601ToDateOnly(ADate, Result) then
    Result := DateOf(JSONToDate(ADate, AOptions, ADefault));
end;



procedure CopyStream(ASourceStream, ADestStream: TStream;
  AOverWriteDest: Boolean = True; AThenResetDestPosition: Boolean = True);
begin
  if AOverWriteDest then
    ADestStream.Size := 0;
  ADestStream.CopyFrom(ASourceStream, 0);
  if AThenResetDestPosition then
    ADestStream.Position := 0;
end;


function StreamToJSONValue(const AStream: TStream; const AEncoding: TEncoding): TJSONValue;
var
  LEncoding: TEncoding;
  LJSONString: string;
begin
  LEncoding := AEncoding;
  if not Assigned(LEncoding) then
    LEncoding := TEncoding.UTF8;

  LJSONString := LEncoding.GetString(StreamToBytes(AStream));
  Result := TJSONObject.ParseJSONValue(LJSONString);
end;

procedure JSONValueToStream(const AValue: TJSONValue; const ADestStream: TStream; const AEncoding: TEncoding);
var
  LEncoding: TEncoding;
  LBytes: TBytes;
begin
  if not (Assigned(AValue) and Assigned(ADestStream)) then
    Exit;

  LEncoding := AEncoding;
  if not Assigned(LEncoding) then
    LEncoding := TEncoding.UTF8;

  LBytes := LEncoding.GetBytes(AValue.ToJSON);
  ADestStream.Write(LBytes, Length(LBytes));
end;

function StringArrayToString(const AArray: TArray<string>; const ADelimiter: string = ','): string;
begin
  Result := SmartConcat(AArray, ADelimiter);
end;

function EnsurePrefix(const AString, APrefix: string; const AIgnoreCase: Boolean = True): string;
begin
  Result := AString;
  if Result <> '' then
  begin
    if (AIgnoreCase and not StartsText(APrefix, Result))
      or not StartsStr(APrefix, Result) then
      Result := APrefix + Result;
  end;
end;

function EnsureSuffix(const AString, ASuffix: string; const AIgnoreCase: Boolean = True): string;
begin
  Result := AString;
  if Result <> '' then
  begin
    if (AIgnoreCase and not EndsText(ASuffix, Result))
      or not EndsStr(ASuffix, Result) then
      Result := Result + ASuffix;
  end;
end;

function StripPrefix(const APrefix, AString: string): string;
begin
  Result := AString;
  if APrefix <> '' then
    while StartsStr(APrefix, Result) do
      Result := RightStr(Result, Length(Result) - Length(APrefix));
end;

function StripSuffix(const ASuffix, AString: string): string;
begin
  Result := AString;
  if ASuffix <> '' then
    while EndsStr(ASuffix, Result) do
      Result := LeftStr(Result, Length(Result) - Length(ASuffix));
end;

function SmartConcat(const AArgs: array of string; const ADelimiter: string = ',';
  const AAvoidDuplicateDelimiter: Boolean = True; const ATrim: Boolean = True;
  const ACaseInsensitive: Boolean = True): string;
var
  LIndex: Integer;
  LValue: string;
begin
  Result := '';
  for LIndex := 0 to Length(AArgs) - 1 do
  begin
    LValue := AArgs[LIndex];
    if ATrim then
      LValue := Trim(LValue);
    if AAvoidDuplicateDelimiter then
      LValue := StripPrefix(ADelimiter, StripSuffix(ADelimiter, LValue));

    if (Result <> '') and (LValue <> '') then
      Result := Result + ADelimiter;

    Result := Result + LValue;
  end;
end;

function BooleanToTJSON(AValue: Boolean): TJSONValue;
begin
  if AValue then
    Result := TJSONTrue.Create
  else
    Result := TJSONFalse.Create;
end;

function HTMLEncode(const AValue: string): string;
begin
{$IFDEF FPC}
  // THTMLEncoding of FPC copies the UTF-16 entities as bytes: "& a m" (a bug to report)
  Result := AValue.Replace('&', '&amp;').Replace('<', '&lt;').Replace('>', '&gt;').Replace('"', '&quot;');
{$ELSE}
  Result := TNetEncoding.HTML.Encode(AValue);
{$ENDIF}
end;

function URLEncodeForm(const AValue: string): string;
{$IFDEF FPC}
var
  LByte: Byte;
{$ENDIF}
begin
{$IFDEF FPC}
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
{$ELSE}
  Result := TNetEncoding.URL.EncodeForm(AValue, [], TEncoding.UTF8);
{$ENDIF}
end;

function GenerateRandomSecret(const ABytes: Integer): string;
var
  LGuidBytes: TBytes;
  LIndex: Integer;
begin
  Result := '';
  LGuidBytes := [];
  for LIndex := 0 to ABytes - 1 do
  begin
    if LIndex mod 16 = 0 then
      LGuidBytes := TGUID.NewGuid.ToByteArray;
    Result := Result + LowerCase(IntToHex(LGuidBytes[LIndex mod 16], 2));
  end;
end;

function Base64UrlDecodeToString(const AValue: string): string;
var
  LBase64: string;
begin
  LBase64 := AValue.Replace('-', '+').Replace('_', '/');
  case Length(LBase64) mod 4 of
    2: LBase64 := LBase64 + '==';
    3: LBase64 := LBase64 + '=';
  end;
  Result := TEncoding.UTF8.GetString(TNetEncoding.Base64.DecodeStringToBytes(LBase64));
end;

function CreateCompactGuidStr: string;
var
  LIndex: Integer;
  LBytes: TBytes;
begin
  Result := '';
  LBytes := TGUID.NewGuid.ToByteArray();
  for LIndex := 0 to Length(LBytes)-1 do
    Result := Result + IntToHex(LBytes[LIndex], 2);
end;

{ TFormParamFile }

procedure TFormParamFile.Clear;
begin
  FieldName := '';
  FileName := '';
  Bytes := [];
  ContentType := '';
end;

constructor TFormParamFile.CreateFromRequest(const ARequest: IMARSRequest; const AFieldName: string);
begin
  Self := TFormParamFile.CreateFromRequest(ARequest, ARequest.GetFormFileParamIndex(AFieldName));
end;

constructor TFormParamFile.Create(const AFieldName, AFileName: string;
  const ABytes: TBytes; const AContentType: string);
begin
  FieldName := AFieldName;
  FileName := AFileName;
  Bytes := ABytes;
  ContentType := AContentType;
end;

constructor TFormParamFile.CreateFromRequest(const ARequest: IMARSRequest;
  const AFileIndex: Integer);
var
  LFieldName, LFileName, LContentType: string;
  LBytes: TBytes;
begin
  if ARequest.GetFormFileParam(AFileIndex, LFieldName, LFileName, LBytes, LContentType) then
    Self := TFormParamFile.Create(LFieldName, LFileName, LBytes, LContentType) // FPC: Create alone makes a temporary
  else
    raise Exception.CreateFmt('Unable to extract data for file form param index %d', [AFileIndex]);
end;

function TFormParamFile.ToString: string;
begin
  Result := FieldName + '=' + SmartConcat([FileName, ContentType, Length(Bytes).ToString + ' bytes']);
end;

{ TFormParam }

function TFormParam.AsFile: TFormParamFile;
begin
  Result := Value.AsType<TFormParamFile>;
end;

procedure TFormParam.Clear;
begin
  FieldName := '';
  Value := TValue.Empty;
end;

constructor TFormParam.Create(const AFieldName: string; const AValue: TValue);
begin
  Clear;
  FieldName := AFieldName;
  Value := AValue;
end;

constructor TFormParam.CreateFile(const AFieldName, AFileName: string;
  const ABytes: TBytes; const AContentType: string);
begin
  Self := TFormParam.Create(AFieldName
  , TValue.From<TFormParamFile>(
      TFormParamFile.Create(AFieldName, AFileName, ABytes, AContentType)
    )
  );
end;

constructor TFormParam.CreateFromRequest(const ARequest: IMARSRequest;
  const AFileIndex: Integer);
var
  LValue: TFormParamFile;
begin
  Clear;
  LValue := TFormParamFile.CreateFromRequest(ARequest, AFileIndex);
  Value := TValue.From<TFormParamFile>(LValue);
  FieldName := LValue.FieldName;
end;

constructor TFormParam.CreateFromRequest(const ARequest: IMARSRequest;
  const AFieldName: string);
var
  LIndex: Integer;
begin
  Clear;
  LIndex := ARequest.GetFormParamIndex(AFieldName);
  if LIndex <> -1 then
  begin
    FieldName := AFieldName;
    Value := ARequest.GetFormParamValue(LIndex);
  end
  else
  begin
    FieldName := AFieldName;
    Value := TValue.From<TFormParamFile>(
      TFormParamFile.CreateFromRequest(ARequest, AFieldName)
    );
  end;
end;

function TFormParam.IsFile: Boolean;
begin
  Result := Value.IsType<TFormParamFile>;
end;

function TFormParam.ToString: string;
begin
  if IsFile then
    Result := AsFile.ToString
  else
    Result := FieldName + '=' + Value.ToString;
end;

class function TFormParam.ToString(const AArray: TArray<TFormParam>): string;
var
  LItems: TArray<string>;
  LIndex: Integer;
  LItem: string;
begin
  LItems := [];
  for LIndex := Low(AArray) to High(AArray) do
  begin
    LItem := AArray[LIndex].ToString;
    LItems := LItems + [LItem];
  end;
  Result := string.Join(sLineBreak, LItems);
end;

{ TDump }

class procedure TDump.Request(const ARequest: IMARSRequest;
  const AFileName: string);
var
  LSS: TStringStream;
  LHeaders: string;
  LRawString: string;
  LBytesStream: TBytesStream;
begin
  try
    try
      LRawString := 'Content: ' + ARequest.Content;
    except
      try
        LRawString := TEncoding.UTF8.GetString(ARequest.RawContent);
      except
        try
          LBytesStream := TBytesStream.Create(ARequest.RawContent);
          try
            LRawString := StreamToString(LBytesStream);
          finally
            LBytesStream.Free;
          end;
        except
          LRawString := 'Unable to read content: ' + Length(ARequest.RawContent).ToString + ' bytes';
        end;
      end;
    end;

    LHeaders := string.join(sLineBreak, [
      'RawPath: ' + ARequest.RawPath
    , 'Method: ' + ARequest.Method
    , 'Authorization: ' + ARequest.Authorization
    , 'Accept: ' + ARequest.Accept

//    , 'ContentFields: ' + ARequest.ContentFields.CommaText
//    , 'CookieFields: ' + ARequest.CookieFields.CommaText
//    , 'QueryFields: ' + ARequest.QueryFields.CommaText

//    , 'ContentType: ' + ARequest.ContentType
//    , 'ContentEncoding: ' + ARequest.ContentEncoding
//    , 'ContentLength: ' + ARequest.ContentLength.ToString
//    , 'ContentVersion: ' + ARequest.ContentVersion

//    , 'RemoteAddr: ' + ARequest.RemoteAddr
//    , 'RemoteHost: ' + ARequest.RemoteHost
//    , 'RemoteIP: ' + ARequest.RemoteIP
    ]);

    LSS := TStringStream.Create(LHeaders + sLineBreak + sLineBreak + LRawString);
    try
      LSS.SaveToFile(AFileName);
    finally
      LSS.Free;
    end;
  except on E:Exception do
    begin
      LSS := TStringStream.Create('Error: ' + E.ToString);
      try
        LSS.SaveToFile(AFileName);
      finally
        LSS.Free;
      end;
    end;
    // no exceptions allowed outside here
  end;
end;

{ TStringArrayHelper }

function TStringArrayHelper.RemoveDuplicates: TArray<string>;
var
  LStringList: TStringList;
begin
  LStringList := TStringList.Create;
  try
    LStringList.Sorted := True;
    LStringList.Duplicates := dupIgnore;
    LStringList.AddStrings(Self);
    Result := LStringList.ToStringArray;
  finally
    LStringList.Free;
  end;
end;

function TStringArrayHelper.StartsWith(const AArray: TArray<string>; const AIgnoreCase: Boolean): Boolean;
var
  LCompareFunc: TStringCompareFunc;
begin
  if Length(Self) < Length(AArray) then
    Exit(False);

  LCompareFunc := nil;
  if AIgnoreCase then
    LCompareFunc := function (const AString1, AString2: string): Boolean
    begin
      Result := SameText(AString1, AString2); // case insensitive
    end
  else
    LCompareFunc := function (const AString1, AString2: string): Boolean
    begin
      Result := AString1 = AString2; // case sensitive
    end;

  Result := StartsWith(AArray, LCompareFunc);
end;

function TStringArrayHelper.StartsWith(const AArray: TArray<string>;
  const ACompareFunc: TStringCompareFunc): Boolean;
var
  LCommonLength, LIndex: Integer;
begin
  Result := True;

  if Length(Self) < Length(AArray) then
  begin
    Result := False;
    Exit;
  end;

  LCommonLength := Min(Length(Self), Length(AArray));
  for LIndex := 0 to LCommonLength-1 do
  begin
    if not ACompareFunc(Self[LIndex], AArray[LIndex]) then
    begin
      Result := False;
      Exit;
    end;
  end;
end;

function TStringArrayHelper.SubArray(const AStartIndex: Integer): TArray<string>;
begin
  Result := Copy(Self, AStartIndex, MAXINT);
end;

function TStringArrayHelper.SubArray(const AStartIndex: Integer; const ACount: Integer): TArray<string>;
begin
  Result := Copy(Self, AStartIndex, ACount);
end;

function TStringArrayHelper.Contains(const AString: string): Boolean;
{$ifndef Delphi12Athens_UP}
var
  LIndex: Integer;
{$endif}
begin
  {$ifdef Delphi12Athens_UP}
  Result := {$IFDEF FPC}TArrayHelper<string>.Contains{$ELSE}TArray.Contains<string>{$ENDIF}(Self, AString);
  {$else}
  for LIndex := Low(Self) to High(Self) do
    if AString = Self[LIndex] then
      Exit(True);
  Result := False;
  {$endif}
end;

end.
