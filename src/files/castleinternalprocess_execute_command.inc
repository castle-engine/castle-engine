{%MainUnit castleinternalprocess.pas}

{$ifdef read_interface}

{ Copy current environemt variables.
  Useful as a starting point for the OverrideEnvironment parameter of
  @link(ExecuteCommand), @link(ExecuteCommandCapture) and others. }
function EnvironmentStrings: TStringList;

{ Find absolute filename of an executable, given its name.

  ExeName can be either an absolute filename (with extension like @code(.exe)
  on Windows) or just the name of executable to find on environment variable
  $PATH (without extension, even on Windows).

  If ExeName is not found, raises an exception.

  There's no need to process your ExeName with this function before passing it
  to @link(ExecuteCommand) and friends. But you should process it with this function
  if you use directly TCastleProcess and want to set
  @code(TCastleProcess.Executable). }
function AbsoluteExeName(const ExeName: String): String;

type
  { Line filtering used by @link(ExecuteCommandCapture) and friends.
    You can process the variable Line in any way.
    Return whether to pass it (return @false to completely discard it,
    any edits to Line don't matter then). }
  TLineFiltering = function (var Line: String; const Data: Pointer): Boolean;

  { Possible flags for @link(ExecuteCommand) and friends. }
  TExecuteCommandFlag = (ecNoConsole);

  { Set of flags for @link(ExecuteCommand) and friends. }
  TExecuteCommandFlags = set of TExecuteCommandFlag;

{$ifdef CASTLE_PROCESS_AVAILABLE}

{ Run command in the given directory with the given arguments,
  wait for it to finish.

  The stdout/stderr of the command are not captured anywhere,
  they are passed-through as our stdout/stderr.
  This is in contrast to ExecuteCommandCapture that captures output to String.

  Optionally can override environment variables.
  If OverrideEnvironment is <> nil, then we override environment variables for
  the executed process. Example usage, to merely override a few select
  variables, looks like this:

  @longCode(#
  var
    OverrideEnvironment: TStringList;
  begin
    OverrideEnvironment := EnvironmentStrings; // start from current environment
    try
      OverrideEnvironment.Values['MY_VARIABLE_1_NAME'] := 'my_variable_1_value';
      OverrideEnvironment.Values['MY_VARIABLE_2_NAME'] := 'my_variable_2_value';
      ExecuteCommand(CurrentDirectory, ExeName, Options, OverrideEnvironment);
    finally
      FreeAndNil(OverrideEnvironment);
    end;
  end;
  #)

  This routine is similar to the standard ExecuteProcess in FPC.

  @param(CurrentDirectory Directory in which to run the command.
    The child process will see this as its current directory (GetCurrentDir()
    in Pascal).
    If empty (''), uses current directory of our process.)

  @param(ExeName Executable name, either an absolute filename (with extension
    like @code(.exe) on Windows) or just the name of executable to find on
    environment variable $PATH (without extension, even on Windows).)

  @param(OverrideEnvironment
    When not nil, overrides environment variables for the process.
    You can start from EnvironmentStrings.
    Remember to free the passed TStringList after calling this routine.) }
procedure ExecuteCommand(const CurrentDirectory: String;
  ExeName: String;
  const Options: array of string;
  out ExitStatus: Integer;
  const Flags: TExecuteCommandFlags = [];
  const OverrideEnvironment: TStringList = nil);

{ Run command in the given directory with the given arguments,
  wait for it to finish.

  Checks the exit status, and raises an exception if it is not 0.
  This is in contrast to ExecuteCommand that doesn't check the exit status,
  and only returns it. }
procedure ExecuteCommandCheckStatus(const CurrentDirectory: String;
  const ExeName: String;
  const Options: array of string;
  const Flags: TExecuteCommandFlags = [];
  const OverrideEnvironment: TStringList = nil);

{$endif CASTLE_PROCESS_AVAILABLE}

{$if defined(HAS_STANDARD_PROCESS) or (defined(DELPHI) and defined(MSWINDOWS))} // FPC: full TProcess; Delphi/Windows: own WinAPI implementation

{ Run command in the given directory with the given arguments,
  gathering the output (including error output, so we capture stdout and stderr)
  to a string.

  Optionally can filter the gathered output (if LineFiltering is not nil).

  Optionally can override environment variables.
  See @link(ExecuteCommand) for details and example.

  This routine is similar to the standard Process.RunCommandIndir in FPC >= 2.6.4,
  but also captures error output, and enables filtering, and enables
  environment variable overrides.

  @param(CurrentDirectory Directory in which to run the command.
    The child process will see this as its current directory (GetCurrentDir()
    in Pascal).
    If empty (''), uses current directory of our process.)

  @param(ExeName Executable name, either an absolute filename (with extension
    like @code(.exe) on Windows) or just the name of executable to find on
    environment variable $PATH (without extension, even on Windows).)

  @param(OutputString Standard output (stdout) and standard error output
    (stderr) of the command.)

  @param(LineFiltering Allows to filter the gathered lines, see TLineFiltering docs.)

  @param(LineFilteringData Passed to the LineFiltering callback.
    Ignored if LineFiltering is nil.)

  @param(OverrideEnvironment
    When not nil, overrides environment variables for the process.
    You can start from EnvironmentStrings.
    Remember to free the passed TStringList after calling this routine.)

  @param(PassThrough
    If @true, we let the collected output (stdout and stderr combined)
    to go to our output.) }
procedure ExecuteCommandCapture(
  const CurrentDirectory: String;
  ExeName: String; const Options: array of string;
  out OutputString: String; out ExitStatus: integer;
  const LineFiltering: TLineFiltering = nil;
  const LineFilteringData: Pointer = nil;
  const Flags: TExecuteCommandFlags = [];
  const OverrideEnvironment: TStringList = nil;
  const PassThrough: Boolean = false); overload;

{$endif}

{$endif read_interface}

{$ifdef read_implementation}

{ Output capturing API ------------------------------------------------------- }

type
  { Read from Source stream (with the option to read without blocking) all contents.

    Collected contents can be obtained by calling @link(Collected)
    (it should be used only once all ReadAvailable and ReadEverything calls are done).

    The TCaptureOutput class doesn't process the contents in any way.
    When it reads newline characters (#10, #13) they are treated
    just like any other character.
    Descendants like TCaptureOutputFilter may have different behavior. }
  TCaptureOutput = class
  strict private
    const
     { Original code for this adjusted from fpc/trunk/packages/fcl-process/src/process.pp ,
       although reworked many times.
       MaxReadBytes is not too small to avoid fragmentation when reading large files. }
      MaxReadBytes = 65536;
    var
      OutputUsefulCount: Integer;
      OutputString: String;
  protected
    function ReadCore: Integer; virtual;
  public
    Source: TStream;

    { Also write everything you collect to out output (stdout).
      Note that it's not a perfect "passthrough": we collect both stdout and stderr
      from the child process, and output it always on our stdout.
      So we redirect child's stdout to our stderr. }
    PassThrough: Boolean;

    { Read from Source stream as much bytes as possible (without blocking waiting for more). }
    procedure ReadAvailable;

    { Read from Source stream all remaining bytes. }
    procedure ReadEverything;

    { Return read contents so far. Call this only after all the reading is done. }
    function Collected: String; virtual;

    { Create new instance of TCaptureOutput or a descendant,
      like TCaptureOutputFilter, suitable for given parameters. }
    class function Construct(const ASource: TStream;
      const ALineFiltering: TLineFiltering;
      const ALineFilteringData: Pointer): TCaptureOutput; static;
  end;

  { API just like ancestor, but filters the read lines through LineFiltering callback.
    Output line endings are also converted to native (LineEnding) along the way. }
  TCaptureOutputFilter = class(TCaptureOutput)
  strict private
    { Note that TCaptureOutputFilter has entirely different implementation than
      ancestor. While it also defines private MaxReadBytes and OutputString,
      they are used in very different way. }
    const
      MaxReadBytes = 65536;
    var
      OutputString: String;
      Buffer: String;
      PendingLine: String;
  protected
    function ReadCore: Integer; override;
  public
    LineFiltering: TLineFiltering; //< Never @nil
    LineFilteringData: Pointer;
    constructor Create;
    function Collected: String; override;
  end;

{ Output capturing: TCaptureOutput -------------------------------- }

function TCaptureOutput.ReadCore: Integer;
begin
  SetLength(OutputString, OutputUsefulCount + MaxReadBytes);
  Result := Source.Read(OutputString[1 + OutputUsefulCount], MaxReadBytes);
  if PassThrough then
    Write(Copy(OutputString, 1 + OutputUsefulCount, Result));
  if Result > 0 then
    Inc(OutputUsefulCount, Result);
end;

procedure TCaptureOutput.ReadAvailable;
var
  NumBytes: Integer;
begin
  NumBytes := ReadCore;
  if NumBytes = 0 then
  begin
    Sleep(100); // when no data, wait a bit instead of wasting CPU trying to query stream
    Exit;
  end;
end;

procedure TCaptureOutput.ReadEverything;
var
  NumBytes: Integer;
begin
  repeat
    NumBytes := ReadCore;
  until NumBytes <= 0;
end;

function TCaptureOutput.Collected: String;
begin
  SetLength(OutputString, OutputUsefulCount);
  Result := OutputString;
end;

class function TCaptureOutput.Construct(const ASource: TStream;
  const ALineFiltering: TLineFiltering;
  const ALineFilteringData: Pointer): TCaptureOutput;
begin
  if Assigned(ALineFiltering) then
  begin
    Result := TCaptureOutputFilter.Create;
    TCaptureOutputFilter(Result).LineFiltering := ALineFiltering;
    TCaptureOutputFilter(Result).LineFilteringData := ALineFilteringData;
  end else
  begin
    Result := TCaptureOutput.Create;
  end;
  Result.Source := ASource;
end;

{ Output capturing: TCaptureOutputFilter ------------------------------------- }

constructor TCaptureOutputFilter.Create;
begin
  inherited;
  SetLength(Buffer, MaxReadBytes);
end;

function TCaptureOutputFilter.ReadCore: Integer;
var
  NewlinePos, PreviousPendingLineLength, NextLineStart: Integer;
  Line: String;
  LineAllow: Boolean;
begin
  Result := Source.Read(Buffer[1], MaxReadBytes);

  if Result = 0 then
    Exit;

  PreviousPendingLineLength := Length(PendingLine);
  PendingLine := PendingLine + Copy(Buffer, 1, Result);

  // in a loop, remove as much lines from PendingLine as possible
  repeat
    // Using here CharsPosEx instead of CharsPos
    // is just optimization to not search entire PendingLine every time.
    NewlinePos := CharsPosEx([#10, #13], PendingLine, PreviousPendingLineLength + 1);

    if NewlinePos = 0 then Break;

    // we have a line -- filter it and possibly add to OutputString
    Line := Copy(PendingLine, 1, NewlinePos - 1);
    LineAllow := LineFiltering(Line, LineFilteringData);
    if LineAllow then
    begin
      OutputString := OutputString + Line + LineEnding;
      if PassThrough then
        Writeln(Line);
    end;

    { If this is followed by 2nd newline character, we want to consume it.

      TODO: We here assume that both newline characters will be returned by Source.Read,
      which may not be true (when newline is 2-character, like on #13#10,
      it is possible that line break will be split across MaxReadBytes borders).
      When this assumption will break, we'll just cause an additional newline,
      which is acceptable for now. }

    if (NewlinePos + 1 <= Length(PendingLine)) and
       { check we have #13 followed by #10 or #10 followed by #13.
         Be careful to *not* eat #10 followed by #10, as that would
         make us silently consume empty lines in files with Unix line ending. }
       ( ( (PendingLine[NewlinePos] = #10) and (PendingLine[NewlinePos + 1] = #13) ) or
         ( (PendingLine[NewlinePos] = #13) and (PendingLine[NewlinePos + 1] = #10) ) ) then
      NextLineStart := NewlinePos + 2
    else
      NextLineStart := NewlinePos + 1;

    PendingLine := SEnding(PendingLine, NextLineStart);
    PreviousPendingLineLength := 0; // reset for next CharsPosEx search
  until false;
end;

function TCaptureOutputFilter.Collected: String;
begin
  Result := OutputString + PendingLine;
  PendingLine := '';
end;

{ Environment strings -------------------------------------------------------- }

function EnvironmentStrings: TStringList;

{$if defined(FPC)}
// FPC cross-platform implementation using SysUtils.GetEnvironmentXxx.
var
  I: Integer;
  S: String;
begin
  Result := TStringList.Create;
  for I := 1 to GetEnvironmentVariableCount do
  begin
    S := GetEnvironmentString(I);

    {$ifdef WASI}
    { Right now, on WebAssembly, GetEnvironmentVariableCount returns 1
      and GetEnvironmentString(1) has something weird and seemingly random
      like "CWBOTBWC521". }
    if Pos('=', S) = 0 then
    begin
      WritelnWarning('Ignoring weird (invalid, random?) environment string on WebAssembly: "%s"', [S]);
      Continue;
    end;
    {$endif}

    { Avoid weird lines "=::=::\" on Windows 11.
      See comments below for Delphi. }
    if (S <> '') and (S[1] <> '=') then
      Result.Add(S);
  end;
end;

{$elseif defined(DELPHI) and defined(MSWINDOWS)}
// For Delphi/Windows, use WinApi GetEnvironmentStrings.
var
  EnvBlock, P: PChar;
  S: String;
begin
  Result := TStringList.Create;
  { GetEnvironmentStrings returns a block of consecutive #0-terminated
    "name=value" strings, the whole block terminated by an additional #0. }
  EnvBlock := GetEnvironmentStrings;
  try
    P := EnvBlock;
    while P^ <> #0 do
    begin
      S := P; // convert the #0-terminated PChar to String
      { Skip the special entries that begin with "=", which would then
        imply env variable with name = '', so unexpected by various APIs,
        TStringList.Values[] is not ready for this.

        On Windows:
        - this claims you may see environment like "=X:",
          https://devblogs.microsoft.com/oldnewthing/20100506-00/?p=14133 ,
          although this is not confirmed on Windows 11.

        - but we see environment "=::=::\" on Windows 11, so avoid it.
          Saw also on https://stackoverflow.com/questions/10431689/what-are-these-strange-environment-variables ,
          without a real explanation (all answers refer to above article
          about "=X:").
      }
      if (S <> '') and (S[1] <> '=') then
         Result.Add(S);
      Inc(P, Length(S) + 1); // advance past this string and its #0
    end;
  finally
    FreeEnvironmentStrings(EnvBlock);
  end;
end;

{$else}
begin
  Result := TStringList.Create;
  WritelnWarning('EnvironmentStrings not implemented for this compiler and platform');
end;

{$endif}

{ AbsoluteExeName ------------------------------------------------------------ }

function AbsoluteExeName(const ExeName: String): String;
begin
  if IsPathAbsolute(ExeName) then
    Result := ExeName
  else
  begin
    { Use FindExe, to use our fixed PathFileSearch.
      It fixes old FPC bug, FPC could accidentally find "ant" directory as "ant"
      executable (likely caused by old FPC FileExists implementation on Unix
      that answered true for directories, fixed since then). }
    Result := FindExe(ExeName);
    if Result = '' then
      raise Exception.CreateFmt('Cannot find "%s" on environment variable $PATH. Make sure "%s" is installed and $PATH is configured correctly',
        [ExeName, ExeName]);
  end;
end;

{ ExecuteCommand and friends ------------------------------------------------- }

{$ifdef CASTLE_PROCESS_AVAILABLE}

procedure ExecuteCommand(const CurrentDirectory: String;
  ExeName: String;
  const Options: array of string;
  out ExitStatus: Integer;
  const Flags: TExecuteCommandFlags = [];
  const OverrideEnvironment: TStringList = nil);
var
  P: TCastleProcess;
  I: Integer;
begin
  // default out values
  ExitStatus := 0;

  ExeName := AbsoluteExeName(ExeName);

  P := TCastleProcess.Create(nil);
  try
    P.Executable := ExeName;
    if CurrentDirectory <> '' then
      P.CurrentDirectory := CurrentDirectory;
    if High(Options) >= 0 then
      for I := Low(Options) to High(Options) do
        P.Parameters.Add(Options[I]);
    WritelnLog('Calling ' + ExeName);
    WritelnLog(P.Parameters.Text);

    if ecNoConsole in Flags then
      P.Options := P.Options + [poNoConsole];
    if OverrideEnvironment <> nil then
      P.Environment := OverrideEnvironment;

    P.Execute;
    P.WaitOnExit;

    ExitStatus := P.ExitStatus;
  finally FreeAndNil(P) end;
end;

procedure ExecuteCommandCheckStatus(const CurrentDirectory: String;
  const ExeName: String;
  const Options: array of string;
  const Flags: TExecuteCommandFlags = [];
  const OverrideEnvironment: TStringList = nil);
var
  ExitStatus: Integer;
begin
  ExecuteCommand(CurrentDirectory, ExeName, Options, ExitStatus, Flags,
    OverrideEnvironment);
  if ExitStatus <> 0 then
    raise Exception.CreateFmt('Command "%s" exited with non-zero exit status %d', [
      ExeName,
      ExitStatus
    ]);
end;

{$endif CASTLE_PROCESS_AVAILABLE}

{$if defined(HAS_STANDARD_PROCESS)} // needs full TProcess

procedure ExecuteCommandCapture(const CurrentDirectory: String;
  ExeName: String;const Options: array of string;
  out OutputString: String; out ExitStatus: integer;
  const LineFiltering: TLineFiltering = nil;
  const LineFilteringData: Pointer = nil;
  const Flags: TExecuteCommandFlags = [];
  const OverrideEnvironment: TStringList = nil;
  const PassThrough: Boolean = false);
var
  P: TCastleProcess;
  I: Integer;
  Capture: TCaptureOutput;
begin
  // default out values
  OutputString := '';
  ExitStatus := 0;

  ExeName := AbsoluteExeName(ExeName);

  P := TCastleProcess.Create(nil);
  try
    P.Executable := ExeName;
    if CurrentDirectory <> '' then
      P.CurrentDirectory := CurrentDirectory;
    if High(Options) >= 0 then
      for I := Low(Options) to High(Options) do
        P.Parameters.Add(Options[I]);
    WritelnLog('Calling ' + ExeName);
    WritelnLog(P.Parameters.Text);

    P.Options := [poUsePipes, poStderrToOutPut];
    if ecNoConsole in Flags then
      P.Options := P.Options + [poNoConsole];
    if OverrideEnvironment <> nil then
      P.Environment := OverrideEnvironment;
    P.Execute;

    Capture := TCaptureOutput.Construct(P.Output, LineFiltering, LineFilteringData);
    try
      Capture.PassThrough := PassThrough;

      // wait until P finishes, read OutputString
      while P.Running do
        Capture.ReadAvailable;
      Capture.ReadEverything;
      OutputString := Capture.Collected;
    finally FreeAndNil(Capture) end;

    ExitStatus := P.ExitStatus;
  finally FreeAndNil(P) end;
end;

{$elseif defined(DELPHI) and defined(MSWINDOWS)}

{ Delphi/Windows implementation of ExecuteCommandCapture,
  directly using WinAPI (CreatePipe + CreateProcess),
  as minimal TCastleProcess for Delphi has no pipes. }

{ Quote one argument for CreateProcess command-line, following the rules
  of Microsoft C runtime / CommandLineToArgvW. }
function QuoteWindowsArg(const S: String): String;
var
  I, Backslashes: Integer;
begin
  if (S <> '') and (LastDelimiter(' '#9#10#11'"', S) = 0) then
    Exit(S);
  Result := '"';
  Backslashes := 0;
  for I := 1 to Length(S) do
  begin
    if S[I] = '\' then
      Inc(Backslashes)
    else
    begin
      if S[I] = '"' then
        Result := Result + StringOfChar('\', 2 * Backslashes + 1)
      else
        Result := Result + StringOfChar('\', Backslashes);
      Backslashes := 0;
      Result := Result + S[I];
    end;
  end;
  Result := Result + StringOfChar('\', 2 * Backslashes) + '"';
end;

procedure ExecuteCommandCapture(const CurrentDirectory: String;
  ExeName: String;const Options: array of string;
  out OutputString: String; out ExitStatus: integer;
  const LineFiltering: TLineFiltering = nil;
  const LineFilteringData: Pointer = nil;
  const Flags: TExecuteCommandFlags = [];
  const OverrideEnvironment: TStringList = nil;
  const PassThrough: Boolean = false);
var
  CmdLine, EnvBlock, Line: String;
  I: Integer;
  SecAttr: TSecurityAttributes;
  ReadPipe, WritePipe, NulInput, StdOut: THandle;
  StartupInfo: TStartupInfo;
  ProcessInfo: TProcessInformation;
  CreationFlags, Code, BytesRead, BytesWritten: DWORD;
  EnvPtr, DirPtr: PChar;
  Buffer: array [0..65535] of Byte;
  CollectedBytes: TBytesStream;
  Lines: TStringList;
begin
  // default out values
  OutputString := '';
  ExitStatus := 0;

  ExeName := AbsoluteExeName(ExeName);

  CmdLine := QuoteWindowsArg(ExeName);
  for I := Low(Options) to High(Options) do
    CmdLine := CmdLine + ' ' + QuoteWindowsArg(Options[I]);
  WritelnLog('Calling ' + ExeName);
  WritelnLog(CmdLine);

  ReadPipe := 0;
  WritePipe := 0;
  NulInput := INVALID_HANDLE_VALUE;
  try
    { Pipe for child stdout + stderr. Handles inheritable by default,
      then we make our (reading) end not inheritable. }
    FillChar(SecAttr, SizeOf(SecAttr), 0);
    SecAttr.nLength := SizeOf(SecAttr);
    SecAttr.bInheritHandle := True;
    if not CreatePipe(ReadPipe, WritePipe, @SecAttr, 0) then
      RaiseLastOSError;
    if not SetHandleInformation(ReadPipe, HANDLE_FLAG_INHERIT, 0) then
      RaiseLastOSError;

    { Child stdin = NUL, so a child reading stdin gets EOF instead of hanging. }
    NulInput := CreateFile('NUL', GENERIC_READ, FILE_SHARE_READ or FILE_SHARE_WRITE,
      @SecAttr, OPEN_EXISTING, 0, 0);
    if NulInput = INVALID_HANDLE_VALUE then
      RaiseLastOSError;

    FillChar(StartupInfo, SizeOf(StartupInfo), 0);
    StartupInfo.cb := SizeOf(StartupInfo);
    StartupInfo.dwFlags := STARTF_USESTDHANDLES;
    StartupInfo.hStdInput := NulInput;
    StartupInfo.hStdOutput := WritePipe;
    StartupInfo.hStdError := WritePipe; // like poStderrToOutPut

    CreationFlags := CREATE_UNICODE_ENVIRONMENT;
    if ecNoConsole in Flags then
      CreationFlags := CreationFlags or CREATE_NO_WINDOW;

    { Like TProcess: empty Environment means "inherit ours". }
    EnvPtr := nil;
    if (OverrideEnvironment <> nil) and (OverrideEnvironment.Count <> 0) then
    begin
      EnvBlock := '';
      for I := 0 to OverrideEnvironment.Count - 1 do
        EnvBlock := EnvBlock + OverrideEnvironment[I] + #0;
      // PChar adds implicit #0, so block ends with #0#0
      EnvPtr := PChar(EnvBlock);
    end;

    if CurrentDirectory <> '' then
      DirPtr := PChar(CurrentDirectory)
    else
      DirPtr := nil;

    UniqueString(CmdLine); // CreateProcessW may modify the command-line buffer
    if not CreateProcess(nil, PChar(CmdLine), nil, nil, True,
      CreationFlags, EnvPtr, DirPtr, StartupInfo, ProcessInfo) then
      RaiseLastOSError;
    CloseHandle(ProcessInfo.hThread);

    { Close our copies of child-side handles,
      otherwise ReadFile below would never report end of data. }
    CloseHandle(WritePipe);
    WritePipe := 0;
    CloseHandle(NulInput);
    NulInput := INVALID_HANDLE_VALUE;

    CollectedBytes := TBytesStream.Create;
    try
      Flush(Output);
      StdOut := GetStdHandle(STD_OUTPUT_HANDLE);
      // read until the child (and all its children) close the pipe
      while ReadFile(ReadPipe, Buffer, SizeOf(Buffer), BytesRead, nil) and
            (BytesRead > 0) do
      begin
        CollectedBytes.WriteBuffer(Buffer, BytesRead);
        if PassThrough and not Assigned(LineFiltering) then
          WriteFile(StdOut, Buffer, BytesRead, BytesWritten, nil);
      end;

      WaitForSingleObject(ProcessInfo.hProcess, INFINITE);
      if not GetExitCodeProcess(ProcessInfo.hProcess, Code) then
        RaiseLastOSError;
      ExitStatus := Integer(Code);

      { Decode: UTF-8 if valid, otherwise system ANSI codepage
        (e.g. Delphi dcc messages with umlauts). }
      OutputString := TEncoding.UTF8.GetString(CollectedBytes.Bytes, 0,
        Integer(CollectedBytes.Size));
      if Pos(#$FFFD, OutputString) > 0 then
        OutputString := TEncoding.ANSI.GetString(CollectedBytes.Bytes, 0,
          Integer(CollectedBytes.Size));
    finally
      FreeAndNil(CollectedBytes);
      CloseHandle(ProcessInfo.hProcess);
    end;
  finally
    if WritePipe <> 0 then
      CloseHandle(WritePipe);
    if ReadPipe <> 0 then
      CloseHandle(ReadPipe);
    if NulInput <> INVALID_HANDLE_VALUE then
      CloseHandle(NulInput);
  end;

  if Assigned(LineFiltering) then
  begin
    Lines := TStringList.Create;
    try
      Lines.Text := OutputString;
      OutputString := '';
      for I := 0 to Lines.Count - 1 do
      begin
        Line := Lines[I];
        if LineFiltering(Line, LineFilteringData) then
        begin
          OutputString := OutputString + Line + sLineBreak;
          if PassThrough then
            Writeln(Line);
        end;
      end;
    finally FreeAndNil(Lines) end;
  end;
end;

{$endif}

{$endif read_implementation}
