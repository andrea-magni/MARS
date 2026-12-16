unit MARS.Utils.Parameters.IniFile;

interface

uses {$IFDEF FPC}MARS.FPC.Compat, {$ENDIF}
  System.SysUtils, System.Classes, System.IniFiles, System.Generics.Collections
  , MARS.Utils.Parameters;

type
  EMARSParametersIniFileException = class(Exception);

  TMARSParametersIniFileReaderWriter=class
  private
    class procedure LoadIniFile(const AParameters: TMARSParameters; const AIniFile: TMemIniFile;
      const AFileNames: TArray<string>; const ALookup: TFunc<string, string>);
    class function ResolveIncludeFileName(const AFileName, AIncludingFileName: string): string;
  protected
    class function GetActualFileName(const AFileName: string): string;
  public
    // [Include] section: each value is an ini file loaded before the one including it, so the
    // including file wins. Relative paths are relative to the folder of the including file;
    // included files can include other files.
    //   [Include]
    //   Base=..\BaseConfiguration.ini
    const INCLUDE_SECTION = 'Include';

    // Values (and [Include] file names) can refer to environment variables:
    //   DefaultApp.JWT.Secret=${JWT_SECRET}
    //   Port=${PORT:-8080}
    // ${NAME:-default}: the default when NAME is not set or empty; $${ is a literal ${.
    // A value referring to a variable that is not set (and has no default) is ignored,
    // as if the line were commented. The variables of the process win over the ones of a
    // .env file (DOTENV_FILE_NAME) in the folder of the ini file, if there is one.
    // ${file:PATH} is the content of a file (a Docker/Kubernetes secret), without the trailing
    // line breaks; a missing file counts as not set; relative paths start from the folder of the
    // ini file:
    //   DefaultApp.JWT.Secret=${file:/run/secrets/jwt_secret}
    const DOTENV_FILE_NAME = '.env';
    const FILE_REFERENCE_PREFIX = 'file:';

    // the text of AValue with its ${...} references replaced; False when one of them has no value
    class function ExpandReferences(const AValue: string; const ALookup: TFunc<string, string>;
      out AExpanded: string): Boolean;
    // the KEY=VALUE lines of a .env file (# comments, optional export and quotes); nil if no file
    class function LoadDotEnv(const AFileName: string): TDictionary<string, string>;
    // the content of a secret file, trimmed at the end; '' if there is no file
    class function ReadSecretFile(const AFileName: string): string;

    class procedure Load(const AParameters: TMARSParameters;
      const AIniFileName: string = ''; const ABeforeLoad: TProc<TMemIniFile> = nil);
    class procedure Save(const AParameters: TMARSParameters; const AIniFileName: string = '');
    class function IniFileExists(const AIniFileName: string = '') : boolean;
  end;

  TMARSParametersIniFileReaderWriterHelper=class helper for TMARSParameters
  public
    procedure LoadFromIniFile(const AIniFileName: string = ''; const ABeforeLoad: TProc<TMemIniFile> = nil);
    procedure SaveToIniFile(const AIniFileName: string = '');
    function IniFileExists(const AIniFileName: string = '') : boolean;
    function GetFileName(const AIniFileName: string = '') : string;
  end;

implementation

uses
  System.StrUtils
  , System.IOUtils
  , System.Rtti, System.TypInfo
  , MARS.Core.Utils

  ;

{ TMARSParametersIniFileReaderWriter }

class function TMARSParametersIniFileReaderWriter.IniFileExists(const AIniFileName: string): boolean;
begin
  Result:= FileExists(GetActualFileName(AIniFileName));
end;

class function TMARSParametersIniFileReaderWriter.GetActualFileName(
  const AFileName: string): string;
var
  LConfigFileName: string;
begin
  Result := AFileName;
  if Result = '' then
  begin
    if FindCmdLineSwitch('configFileName', LConfigFileName) then
      Result := TPath.GetFullPath(LConfigFileName)
    else
      Result := ChangeFileExt(GetModuleName(HInstance), '.ini');
  end
end;

class procedure TMARSParametersIniFileReaderWriter.Load(
  const AParameters: TMARSParameters; const AIniFileName: string;
  const ABeforeLoad: TProc<TMemIniFile>);
var
  LFileName: string;
  LIniFile: TMemIniFile;
  LDotEnv: TDictionary<string, string>;
  LFolder: string;
begin
  LFileName := GetActualFileName(AIniFileName);
  LFolder := ExtractFilePath(ExpandFileName(LFileName));
  LDotEnv := LoadDotEnv(TPath.Combine(LFolder, DOTENV_FILE_NAME));
  try
    LIniFile := TMemIniFile.Create(LFileName);
    try
      if Assigned(ABeforeLoad) then
        ABeforeLoad(LIniFile);

      LoadIniFile(AParameters, LIniFile, [ExpandFileName(LFileName)]
      , function (AName: string): string
        begin
          if AName.StartsWith(FILE_REFERENCE_PREFIX, True) then
            Exit(ReadSecretFile(TPath.Combine(LFolder, AName.Substring(Length(FILE_REFERENCE_PREFIX)))));

          Result := GetEnvironmentVariable(AName);
          if (Result = '') and Assigned(LDotEnv) then
            LDotEnv.TryGetValue(AName, Result);
        end
      );
    finally
      LIniFile.Free;
    end;
  finally
    LDotEnv.Free;
  end;
end;

class function TMARSParametersIniFileReaderWriter.ExpandReferences(const AValue: string;
  const ALookup: TFunc<string, string>; out AExpanded: string): Boolean;
var
  LBuilder: TStringBuilder;
  LIndex, LEnd, LDefaultAt: Integer;
  LReference, LName, LValue: string;
begin
  Result := True;
  if not AValue.Contains('${') then
  begin
    AExpanded := AValue;
    Exit;
  end;

  LBuilder := TStringBuilder.Create;
  try
    LIndex := 1;
    while LIndex <= Length(AValue) do
    begin
      if Copy(AValue, LIndex, 3) = '$${' then
      begin
        LBuilder.Append('${');
        Inc(LIndex, 3);
      end
      else if Copy(AValue, LIndex, 2) = '${' then
      begin
        LEnd := PosEx('}', AValue, LIndex + 2);
        if LEnd = 0 then // not closed: as it is
        begin
          LBuilder.Append(Copy(AValue, LIndex, MaxInt));
          Break;
        end;
        LReference := Copy(AValue, LIndex + 2, LEnd - LIndex - 2);
        LDefaultAt := Pos(':-', LReference);
        if LDefaultAt > 0 then
          LName := Copy(LReference, 1, LDefaultAt - 1).Trim
        else
          LName := LReference.Trim;

        LValue := ALookup(LName);
        if LValue = '' then
        begin
          if LDefaultAt > 0 then
            LValue := Copy(LReference, LDefaultAt + 2, MaxInt)
          else
            Result := False;
        end;
        LBuilder.Append(LValue);
        LIndex := LEnd + 1;
      end
      else
      begin
        LBuilder.Append(AValue[LIndex]);
        Inc(LIndex);
      end;
    end;
    AExpanded := LBuilder.ToString;
  finally
    LBuilder.Free;
  end;
end;

class function TMARSParametersIniFileReaderWriter.LoadDotEnv(
  const AFileName: string): TDictionary<string, string>;
var
  LLine, LName, LValue: string;
  LEqualAt, LCommentAt: Integer;
begin
  Result := nil;
  if not FileExists(AFileName) then
    Exit;

  Result := TDictionary<string, string>.Create;
  try
    for LLine in TFile.ReadAllLines(AFileName, TEncoding.UTF8) do
    begin
      LValue := LLine.Trim([' ', #9, #$FEFF]); // #$FEFF: a BOM ReadAllLines may leave
      if (LValue = '') or LValue.StartsWith('#') then
        Continue;
      if LValue.StartsWith('export ') then
        LValue := LValue.Substring(Length('export ')).TrimLeft;

      LEqualAt := Pos('=', LValue);
      if LEqualAt < 2 then
        Continue;
      LName := Copy(LValue, 1, LEqualAt - 1).Trim;
      LValue := Copy(LValue, LEqualAt + 1, MaxInt).Trim;

      if (Length(LValue) >= 2) and CharInSet(LValue[1], ['"', '''']) and (LValue[Length(LValue)] = LValue[1]) then
        LValue := Copy(LValue, 2, Length(LValue) - 2)
      else
      begin
        LCommentAt := Pos(' #', LValue); // a comment after an unquoted value
        if LCommentAt > 0 then
          LValue := Copy(LValue, 1, LCommentAt - 1).TrimRight;
      end;

      Result.AddOrSetValue(LName, LValue);
    end;
  except
    Result.Free;
    raise;
  end;
end;

class function TMARSParametersIniFileReaderWriter.ReadSecretFile(const AFileName: string): string;
begin
  Result := '';
  if not FileExists(AFileName) then
    Exit;
  try
    Result := TFile.ReadAllText(AFileName, TEncoding.UTF8);
  except
    on E: Exception do // a secret that is there but cannot be read must not be skipped silently
      raise EMARSParametersIniFileException.CreateFmt('Cannot read the secret file %s: %s', [AFileName, E.Message]);
  end;
  Result := Result.TrimLeft([#$FEFF]).TrimRight;
end;

class function TMARSParametersIniFileReaderWriter.ResolveIncludeFileName(
  const AFileName, AIncludingFileName: string): string;
begin
  Result := AFileName;
  {$IFNDEF MSWINDOWS}
  Result := Result.Replace('\', PathDelim); // an ini file written on Windows (Base=..\Shared.ini) (#370)
  {$ENDIF}
  if TPath.IsRelativePath(Result) then
    Result := TPath.Combine(ExtractFilePath(AIncludingFileName), Result);
  Result := ExpandFileName(Result);
end;

// AFileNames: the file of AIniFile, preceded by the files including it (to detect cycles)
class procedure TMARSParametersIniFileReaderWriter.LoadIniFile(
  const AParameters: TMARSParameters; const AIniFile: TMemIniFile;
  const AFileNames: TArray<string>; const ALookup: TFunc<string, string>);
var
  LSections: TStringList;
  LSection: string;
  LValues: TStringList;
  LIndex: Integer;
  LParameterName: string;
  LName: string;
  LValue: string;
  LFileName: string;
  LIncludedFileName: string;
  LIncludedIniFile: TMemIniFile;
begin
  LFileName := AFileNames[High(AFileNames)];

  LValues := TStringList.Create;
  try
    // included files first, in order: the values of this file win
    AIniFile.ReadSectionValues(INCLUDE_SECTION, LValues);
    for LIndex := 0 to LValues.Count-1 do
    begin
      if not ExpandReferences(LValues.ValueFromIndex[LIndex].Trim, ALookup, LValue) or (LValue = '') then
        Continue;

      LIncludedFileName := ResolveIncludeFileName(LValue, LFileName);
      if MatchText(LIncludedFileName, AFileNames) then
        raise EMARSParametersIniFileException.CreateFmt('Circular [%s] in %s: %s'
          , [INCLUDE_SECTION, LFileName, string.Join(' -> ', AFileNames + [LIncludedFileName])]);
      if not FileExists(LIncludedFileName) then
        raise EMARSParametersIniFileException.CreateFmt('File not found: %s ([%s] %s in %s)'
          , [LIncludedFileName, INCLUDE_SECTION, LValues.Names[LIndex], LFileName]);

      LIncludedIniFile := TMemIniFile.Create(LIncludedFileName);
      try
        LoadIniFile(AParameters, LIncludedIniFile, AFileNames + [LIncludedFileName], ALookup);
      finally
        LIncludedIniFile.Free;
      end;
    end;

    // ini files are case insensitive: so are the parameters read from them
    AIniFile.ReadSectionValues(AParameters.Name, LValues);

    for LIndex := 0 to LValues.Count-1 do
    begin
      LName := LValues.Names[LIndex];
      if not ExpandReferences(LValues.ValueFromIndex[LIndex], ALookup, LValue) then
        Continue;

      AParameters.SetValueIgnoringCase(LName, GuessTValueFromString(LValue), LValue);
    end;


    LSections := TStringList.Create;
    try
      AIniFile.ReadSections(LSections);
      for LSection in LSections do
      begin
        if SameText(LSection, AParameters.Name) or SameText(LSection, INCLUDE_SECTION) then
          Continue; // skip

        AIniFile.ReadSectionValues(LSection, LValues);
        for LIndex := 0 to LValues.Count-1 do
        begin
          LName := LValues.Names[LIndex];
          if not ExpandReferences(LValues.ValueFromIndex[LIndex], ALookup, LValue) then
            Continue;

          LParameterName := TMARSParameters.CombineSliceAndParamName(LSection, LName);

          AParameters.SetValueIgnoringCase(LParameterName, GuessTValueFromString(LValue), LValue);
        end;
      end;
    finally
      LSections.Free;
    end;
  finally
    LValues.Free;
  end;
end;

class procedure TMARSParametersIniFileReaderWriter.Save(
  const AParameters: TMARSParameters; const AIniFileName: string);
var
  LName: string;
  LIniFile: TIniFile;
  LSlice: string;
  LParamName: string;
begin
  LIniFile := TIniFile.Create(GetActualFileName(AIniFileName));
  try
    for LName in AParameters.ParamNames do
    begin
      TMARSParameters.GetSliceAndParamName(LName, LSlice, LParamName);
      if AParameters[LName].Kind = tkInteger then
        LIniFile.WriteInteger(LSlice, LParamName, AParameters[LName].AsInteger)
      else if AParameters[LName].Kind = tkInt64 then
        LIniFile.WriteInteger(LSlice, LParamName, AParameters[LName].AsInt64)
      else
        LIniFile.WriteString(LSlice, LParamName, AParameters[LName].ToString);
    end;
  finally
    LIniFile.Free;
  end;
end;

{ TMARSParametersIniFileReaderWriterHelper }

function TMARSParametersIniFileReaderWriterHelper.GetFileName(
  const AIniFileName: string): string;
begin
  Result:= TMARSParametersIniFileReaderWriter.GetActualFileName(AIniFileName);
end;

function TMARSParametersIniFileReaderWriterHelper.IniFileExists(const AIniFileName: string): boolean;
begin
  Result:= TMARSParametersIniFileReaderWriter.IniFileExists(AIniFileName);
end;

procedure TMARSParametersIniFileReaderWriterHelper.LoadFromIniFile(
  const AIniFileName: string; const ABeforeLoad: TProc<TMemIniFile>);
begin
  TMARSParametersIniFileReaderWriter.Load(Self, AIniFileName, ABeforeLoad);
end;

procedure TMARSParametersIniFileReaderWriterHelper.SaveToIniFile(
  const AIniFileName: string);
begin
  TMARSParametersIniFileReaderWriter.Save(Self, AIniFileName);
end;

end.
