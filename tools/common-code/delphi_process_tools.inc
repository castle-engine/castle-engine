
{$ifdef read_interface}

{$if not defined(HAS_STANDARD_PROCESS) or (not defined(FPC) and defined(MSWINDOWS))} // FPC: full TProcess; Delphi/Windows: own WinAPI implementation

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

{$if not defined(FPC) and defined(MSWINDOWS)}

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

