(*
  Copyright 2025, MARS-Curiosity library

  Home: https://github.com/andrea-magni/MARS
*)
unit MARS.MCP.Stdio;

// The stdio transport of MCP: a local server started by the client (Claude Code, Claude Desktop,
// the MCP Inspector...), which reads the JSON-RPC messages from its standard input, one per line,
// and writes the answers to its standard output, one per line, in UTF-8. Nothing else may be
// written to the standard output: logs and messages go to the standard error.
//
//   TMCPStdioServer.Serve(TMyTools.Create, 'my-tools', '1.0.0');
//
// The tools, resources and prompts are the ones of TMCPDispatcher ([MCPTool], [MCPResource],
// [MCPPrompt] on the methods of an object); no HTTP server, no token: the client starts the
// process with the rights of its user.

interface

uses
  System.Classes, System.SysUtils, System.JSON
, MARS.Core.JSON // ParseJSONValue: nil for invalid JSON under FPC too
, MARS.MCP
;

type
  TMCPStdioServer = class
  private
    FDispatcher: TMCPDispatcher;
    FOwnsDispatcher: Boolean;
  public
    constructor Create(const ADispatcher: TMCPDispatcher; const AOwnsDispatcher: Boolean = False);
    destructor Destroy; override;

    // a message (a line of JSON) and its answer (a line of JSON; empty for a notification)
    function HandleLine(const ALine: string): string;
    // the messages of AInput, until its end, the answers on AOutput (UTF-8, a line each)
    procedure Run(const AInput, AOutput: TStream); overload;
    // the messages of the standard input, until its end, the answers on the standard output
    procedure Run; overload;

    // a dispatcher of AInstance (owned) served on the standard input and output
    class procedure Serve(const AInstance: TObject; const AServerName: string;
      const AServerVersion: string = '1.0.0'; const AInstructions: string = ''); static;

    property Dispatcher: TMCPDispatcher read FDispatcher;
  end;

implementation

{ TMCPStdioServer }

constructor TMCPStdioServer.Create(const ADispatcher: TMCPDispatcher; const AOwnsDispatcher: Boolean);
begin
  inherited Create;
  FDispatcher := ADispatcher;
  FOwnsDispatcher := AOwnsDispatcher;
end;

destructor TMCPStdioServer.Destroy;
begin
  if FOwnsDispatcher then
    FDispatcher.Free;
  inherited;
end;

function TMCPStdioServer.HandleLine(const ALine: string): string;
var
  LMessage: TJSONValue;
  LAnswer: TJSONObject;
begin
  Result := '';
  if ALine.Trim = '' then
    Exit;
  // a line that is not JSON: a parse error (HandleMessage answers nil with one)
  LMessage := TJSONValue.ParseJSONValue(ALine);
  try
    LAnswer := FDispatcher.HandleMessage(LMessage);
    try
      if Assigned(LAnswer) then
        Result := LAnswer.ToJSON;
    finally
      LAnswer.Free;
    end;
  finally
    LMessage.Free;
  end;
end;

procedure TMCPStdioServer.Run(const AInput, AOutput: TStream);

  procedure Answer(const ALine: string);
  var
    LAnswer: string;
    LBytes: TBytes;
  begin
    LAnswer := HandleLine(ALine);
    if LAnswer <> '' then
    begin
      // a line each: JSON has no line breaks outside its strings, where they are escaped
      LBytes := TEncoding.UTF8.GetBytes(LAnswer + #10);
      AOutput.WriteBuffer(LBytes[0], Length(LBytes));
    end;
  end;

{$IFDEF FPC}
// the TStreamReader of FPC (fcl-base) reads AnsiString lines and takes no encoding: the bytes of each line, as UTF-8
var
  LLine: TBytes;
  LLength: Integer;
  LByte: Byte;
begin
  SetLength(LLine, 1024);
  LLength := 0;
  while AInput.Read(LByte, 1) = 1 do
    if LByte = 10 then
    begin
      if (LLength > 0) and (LLine[LLength - 1] = 13) then
        Dec(LLength);
      Answer(TEncoding.UTF8.GetString(LLine, 0, LLength));
      LLength := 0;
    end
    else
    begin
      if LLength = Length(LLine) then
        SetLength(LLine, LLength * 2);
      LLine[LLength] := LByte;
      Inc(LLength);
    end;
  if LLength > 0 then // the last line, without its line break
    Answer(TEncoding.UTF8.GetString(LLine, 0, LLength));
end;
{$ELSE}
var
  LReader: TStreamReader;
begin
  LReader := TStreamReader.Create(AInput, TEncoding.UTF8, False);
  try
    while not LReader.EndOfStream do
      Answer(LReader.ReadLine);
  finally
    LReader.Free;
  end;
end;
{$ENDIF}

procedure TMCPStdioServer.Run;
var
  LLine, LAnswer: string;
begin
  // UTF-8 both ways, whatever the code page of the console
  SetTextCodePage(Input, CP_UTF8);
  SetTextCodePage(Output, CP_UTF8);
  while not Eof(Input) do
  begin
    Readln(Input, LLine);
    LAnswer := HandleLine(LLine);
    if LAnswer <> '' then
    begin
      Write(Output, LAnswer, #10);
      Flush(Output);
    end;
  end;
end;

class procedure TMCPStdioServer.Serve(const AInstance: TObject; const AServerName, AServerVersion,
  AInstructions: string);
var
  LServer: TMCPStdioServer;
begin
  try
    LServer := TMCPStdioServer.Create(TMCPDispatcher.Create(AInstance, AServerName, AServerVersion, AInstructions), True);
    try
      LServer.Run;
    finally
      LServer.Free;
    end;
  finally
    // the dispatcher does not own its instance
    AInstance.Free;
  end;
end;

end.
