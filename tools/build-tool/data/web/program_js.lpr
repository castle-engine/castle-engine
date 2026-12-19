{
  Copyright 2024-2025 Michalis Kamburelis.

  This file is part of "Castle Game Engine".

  "Castle Game Engine" is free software; see the file COPYING.md,
  included in this distribution, for details about the copyright.

  "Castle Game Engine" is distributed in the hope that it will be useful,
  but WITHOUT ANY WARRANTY; without even the implied warranty of
  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

  ----------------------------------------------------------------------------
}

{ Use Pas2js to run a WebAssembly program.
  This allows Pas2js to define WebAssembly environment,
  e.g. where does Pascal Writeln go, expose to WebAssembly API available
  from Pas2js (like WebGL).

  Follows
  https://www.freepascal.org/~michael/articles/fpcwasm1/fpcwasm1.pdf

  This version uses TWASIHostApplication, which provides a few convenience
  things to use WebAssembly (compared to more basic TBrowserApplication).

  See https://castle-engine.io/web for usage docs of engine developers.
  This gets automatically generated and build by
  "castle-engine compile --target=web" tool.
}

{ Show logs (anything Writeln by this program, and by the Wasm program)
  using pas2js BrowserConsole unit?

  This means showing logs as visible content on the page.
  We no longer do this:
  Using browser's console.log is better: not visible by default,
  toggable by F12, browser's developer tools have features like filtering etc. }
{.$define USE_BROWSER_CONSOLE}

uses Classes, SysUtils, Math,
  // pas2js-specific units
  {$ifdef USE_BROWSER_CONSOLE} BrowserConsole, {$endif}
  WasiEnv, Web, BrowserApp, WebWidget, HtmlWidgets, JS,
  WebAssembly, WasiHostApp, JOB_Browser;

{ Downloading ---------------------------------------------------------------- }

type
  TDownloadFailEvent = procedure (const Message: String) of object;

  { Download one file (application data or WebAssembly) using XMLHttpRequest,
    tracking how much was downloaded. }
  TFileDownload = class
  private
    FXhr: TJSXMLHttpRequest;
    procedure DoLoad(Event: TJSProgressEvent);
    procedure DoError(Event: TJSProgressEvent);
    procedure DoAbort(Event: TJSProgressEvent);
    procedure DoProgress(Event: TJSProgressEvent);
  public
    { Short description of what we download, used in messages. }
    Description: String;
    Url: String;

    { Bytes downloaded so far. }
    Loaded: NativeUInt;
    { Total bytes to download. 0 if not known yet
      (we didn't get the first progress event, or HTTP server
      did not send Content-Length). }
    Total: NativeUInt;
    { Download finished successfully, Response is valid. }
    Done: Boolean;
    Response: TJSArrayBuffer;

    { Called when the progress changed. }
    OnProgress: TNotifyEvent;
    { Called when the download finished successfully. }
    OnDone: TNotifyEvent;
    { Called when the download failed. Message is HTML. }
    OnFail: TDownloadFailEvent;

    constructor Create(const ADescription, AUrl: String);
    procedure Start;
    procedure Abort;
  end;

constructor TFileDownload.Create(const ADescription, AUrl: String);
begin
  inherited Create;
  Description := ADescription;
  Url := AUrl;
end;

procedure TFileDownload.Start;
begin
  WriteLn('Downloading ' + Description + ' from ' + Url);
  FXhr := TJSXMLHttpRequest.New;
  FXhr.Open('GET', Url);
  FXhr.ResponseType := 'arraybuffer';
  FXhr.AddEventListener('load', @DoLoad);
  FXhr.AddEventListener('error', @DoError);
  FXhr.AddEventListener('abort', @DoAbort);
  FXhr.AddEventListener('progress', @DoProgress);
  FXhr.Send;
end;

procedure TFileDownload.Abort;
begin
  if (FXhr <> nil) and not Done then
    FXhr.Abort;
end;

const
  HtmlNL = '<br>';
  DownloadErrorSuffix = HtmlNL +
    'Make sure the file is available at the correct URL and served by the HTTP server.' + HtmlNL +
    'See the Developer Tools (F12) console for more information.';

procedure TFileDownload.DoLoad(Event: TJSProgressEvent);
begin
  if FXhr.Status = 200 then
  begin
    Response := TJSArrayBuffer(FXhr.Response);
    Loaded := Response.byteLength;
    { Now we know the total size, even if HTTP server didn't tell us before. }
    Total := Loaded;
    Done := true;
    WriteLn('Downloaded ' + Description + ' successfully, size: ', Loaded);
    if Assigned(OnProgress) then
      OnProgress(Self);
    if Assigned(OnDone) then
      OnDone(Self);
  end else
  begin
    if Assigned(OnFail) then
      OnFail(Format('Failed to download %s: received HTTP status %d.' + DownloadErrorSuffix, [
        Description,
        FXhr.Status
      ]));
  end;
end;

procedure TFileDownload.DoError(Event: TJSProgressEvent);
begin
  if Assigned(OnFail) then
    OnFail('Failed to download ' + Description + '.' + DownloadErrorSuffix);
end;

procedure TFileDownload.DoAbort(Event: TJSProgressEvent);
begin
  if Assigned(OnFail) then
    OnFail('Failed to download ' + Description + ': aborted.' + DownloadErrorSuffix);
end;

procedure TFileDownload.DoProgress(Event: TJSProgressEvent);
begin
  Loaded := Event.Loaded;
  if Event.LengthComputable then
    Total := Event.Total;
  if Assigned(OnProgress) then
    OnProgress(Self);
end;

{ WASI host ------------------------------------------------------------------ }

type
  { WASI host that can instantiate WebAssembly from an already downloaded
    buffer, instead of fetching it again.
    This allows us to download WebAssembly ourselves, in parallel with the data,
    and show the progress of both downloads. }
  TCastleWasiHost = class(TWASIHost)
  protected
    function CreateWebAssembly(aPath: String; aImportObject: TJSObject): TJSPromise; override;
  public
    { Downloaded WebAssembly contents.
      If @nil, we fall back to the default behavior, fetching aPath. }
    WasmBytes: TJSArrayBuffer;
  end;

function TCastleWasiHost.CreateWebAssembly(aPath: String; aImportObject: TJSObject): TJSPromise;

  function InstantiateOK(Res: JSValue): JSValue;
  begin
    Result := Res;
  end;

  function InstantiateFail(Res: JSValue): JSValue;
  begin
    Result := false;
    Console.Log('Instantiating of WebAssembly from ' + aPath + ' failed');
    Console.Log(Res);
    DoInstantiateFail(Res);
  end;

var
  Bytes: TJSArrayBuffer;
begin
  if WasmBytes = nil then
    Exit(inherited CreateWebAssembly(aPath, aImportObject));

  Bytes := WasmBytes;
  { WebAssembly.instantiate makes its own copy, no need to keep it. }
  WasmBytes := nil;
  DoBeforeInstantiate;
  Result := TJSWebAssembly.instantiate(Bytes, aImportObject)._then(
    @InstantiateOK, @InstantiateFail);
end;

{ Main program -------------------------------------------------------------- }

const
  { How much of the progress bar (in percent) shows the downloads.
    The rest shows preparing (compiling) the WebAssembly.
    The bar reaches 100% right before the application starts. }
  DownloadPercent = 90;

type
  TMyApplication = class(TWASIHostApplication)
  private
    FJsBridge : TJSObjectBridge;
    DataDownload, WasmDownload: TFileDownload;
    { We already showed a fatal error, ignore everything else. }
    Failed: Boolean;
    { WebAssembly program wrote that it has an unhandled exception,
      we wait for the line with the exception message. }
    WasmCrashing: Boolean;

    { Check whether the browser can create WebGL context.
      Without it, the application cannot render anything. }
    function WebGLAvailable: Boolean;
    { Show (as fatal error) that the WebAssembly program stopped with given error. }
    procedure ShowWasmCrash(const ErrorMessage: String);

    function DoBeforeStart(Sender: TObject;
      ADescriptor: TWebAssemblyStartDescriptor): Boolean;
    procedure DoWrite(Sender: TObject; aOutput: String);

    { Update HTML progress bar and info. }
    procedure UpdateProgress(const PercentProgress: Integer; const Info: String);
    { Update HTML castle-loading-into to show the error to user. }
    procedure ShowFatalError(const Message: String);

    procedure DownloadProgress(Sender: TObject);
    procedure DownloadDone(Sender: TObject);
    procedure DownloadFail(const Message: String);
    function WebAssemblyFail(aValue: JSValue): JSValue;
  protected
    procedure DoRun; override;
    function CreateHost: TWASIHost; override;
  public
    constructor Create(aOwner: TComponent); override;
    destructor Destroy; override;
  end;

constructor TMyApplication.Create(aOwner: TComponent);
begin
  inherited Create(aOwner);
  FJsBridge := TJSObjectBridge.Create(WasiEnvironment);
  // Necessary when the WASM we run is "library", not "program"
  RunEntryFunction := '_initialize';
  OnConsoleWrite := @DoWrite;
end;

function TMyApplication.CreateHost: TWASIHost;
begin
  Result := TCastleWasiHost.Create(Self);
end;

procedure TMyApplication.DoWrite(Sender: TObject; aOutput: String);
var
  Line: String;
begin
  Writeln(aOutput);

  { Detect that WebAssembly program stopped because of an error.
    The program then only writes the error to the output (FPC RTL does it
    on unhandled exception or runtime error) and stops,
    so without this, user would see "Starting application..." forever
    and would need to look at the console to know what happened. }
  Line := Trim(aOutput);
  if Pos('An unhandled exception occurred', Line) = 1 then
    WasmCrashing := true
  else
  if WasmCrashing and (Pos('Exception: ', Line) = 1) then
    ShowWasmCrash(Copy(Line, Length('Exception: ') + 1, MaxInt))
  else
  if Pos('Runtime error ', Line) = 1 then
    ShowWasmCrash(Line);
end;

const
  WebGLHint =
    'This application needs WebGL, which your browser cannot use now.' + HtmlNL +
    'Make sure that graphics (hardware) acceleration is enabled in the browser settings, ' +
    'restart the browser completely, and update your graphics card drivers.' + HtmlNL +
    'You can check whether WebGL works at <a href="https://get.webgl.org/" class="link-light">https://get.webgl.org/</a>.';

function EscapeHtml(const S: String): String;
begin
  Result := S;
  Result := StringReplace(Result, '&', '&amp;', [rfReplaceAll]);
  Result := StringReplace(Result, '<', '&lt;', [rfReplaceAll]);
  Result := StringReplace(Result, '>', '&gt;', [rfReplaceAll]);
end;

procedure TMyApplication.ShowWasmCrash(const ErrorMessage: String);
var
  Message: String;
begin
  if Failed then
    Exit;
  Message := 'The application stopped because of an error:' + HtmlNL +
    EscapeHtml(ErrorMessage);
  if Pos('WebGL', ErrorMessage) <> 0 then
    Message := Message + HtmlNL + HtmlNL + WebGLHint
  else
    Message := Message + HtmlNL +
      'See the Developer Tools (F12) console for more information.';
  ShowFatalError(Message);
end;

function TMyApplication.WebGLAvailable: Boolean;
var
  Canvas: TJSHTMLCanvasElement;
  Context, LoseContext: TJSObject;
begin
  Canvas := Document.createElement('canvas') as TJSHTMLCanvasElement;
  Context := Canvas.getContext('webgl2');
  if Context = nil then
    Context := Canvas.getContext('webgl');
  Result := Context <> nil;

  { Release the test context now, browsers limit the number of WebGL contexts. }
  if Result and isFunction(Context['getExtension']) then
  begin
    LoseContext := TJSObject(TJSFunction(Context['getExtension']).call(
      Context, 'WEBGL_lose_context'));
    if (LoseContext <> nil) and isFunction(LoseContext['loseContext']) then
      TJSFunction(LoseContext['loseContext']).call(LoseContext);
  end;
end;

destructor TMyApplication.Destroy;
begin
  inherited;
end;

procedure TMyApplication.DoRun;

  function CreateDownload(const Description, Url: String): TFileDownload;
  begin
    Result := TFileDownload.Create(Description, Url);
    Result.OnProgress := @DownloadProgress;
    Result.OnDone := @DownloadDone;
    Result.OnFail := @DownloadFail;
  end;

begin
  { Terminate doesn't really do anything we critically need
    (Application.Run ends anyway), but makes it clear that we're done by setting
    Terminated = true. }
  Terminate;

  { Do not make user wait for the download, if we know the application
    cannot work. }
  if not WebGLAvailable then
  begin
    ShowFatalError(WebGLHint);
    Exit;
  end;

  { We download the application data from pas2js,
    and pass it to the WebAssembly program by setting a global
    variable.
    This is easy, and it allows the WASM program to execute similar
    to desktop: it can just assume that data has been read,
    it doesn't need to wait before Application.OnInitialize etc.

    We download the WebAssembly at the same time (not after the data),
    so the whole loading is faster, and the progress bar
    shows the progress of both downloads. }

  DataDownload := CreateDownload('application data',
    '${NAME}_data.zip${RANDOM_URL_SUFFIX}');
  WasmDownload := CreateDownload('WebAssembly',
    '${EXECUTABLE_NAME}.wasm${RANDOM_URL_SUFFIX}');
  DataDownload.Start;
  WasmDownload.Start;
end;

procedure TMyApplication.DownloadProgress(Sender: TObject);

  function MegaBytes(const Bytes: NativeUInt): String;
  begin
    Result := FormatFloat('0.0', Bytes / (1024 * 1024));
  end;

var
  Loaded, Total: NativeUInt;
begin
  if Failed then
    Exit;

  Loaded := DataDownload.Loaded + WasmDownload.Loaded;

  { Show percentage only when we know the size of both files,
    otherwise the progress bar would jump back when we learn the 2nd size. }
  if (DataDownload.Total <> 0) and (WasmDownload.Total <> 0) then
  begin
    Total := DataDownload.Total + WasmDownload.Total;
    UpdateProgress(Floor(DownloadPercent * Min(Loaded, Total) / Total),
      Format('Loading application... (downloading: %s / %s MB)', [
        MegaBytes(Loaded),
        MegaBytes(Total)
      ]));
  end else
    UpdateProgress(0, Format('Loading application... (downloading: %s MB)', [
      MegaBytes(Loaded)
    ]));
end;

procedure TMyApplication.DownloadDone(Sender: TObject);
begin
  if Failed or not (DataDownload.Done and WasmDownload.Done) then
    Exit;

  { Pass the TJSArrayBuffer to WebAssembly through a global variable that
    is read by the WebAssembly program.
    This seems simplest and it means we utilize JOB to pass
    pas2js TJSArrayBuffer -> web assembly IJSArrayBuffer.
    This seems simpler than own TImportExtension, where it's easy to expose
    functions but only with simple parameters, not so easy to pass blob
    of binary data. }
  Document.Properties['CastleApplicationData'] := DataDownload.Response;

  UpdateProgress(DownloadPercent, 'Preparing application...');

  WriteLn('Starting WebAssembly program from ' + WasmDownload.Url);
  (Host as TCastleWasiHost).WasmBytes := WasmDownload.Response;
  { Free the memory, WebAssembly makes its own copy. }
  WasmDownload.Response := nil;
  StartWebAssembly(WasmDownload.Url, true, @DoBeforeStart).catch(@WebAssemblyFail);
end;

procedure TMyApplication.DownloadFail(const Message: String);
begin
  if Failed then
    Exit;
  ShowFatalError(Message);
  { No point in continuing the other download. }
  DataDownload.Abort;
  WasmDownload.Abort;
end;

function TMyApplication.WebAssemblyFail(aValue: JSValue): JSValue;
var
  Message: String;
begin
  Result := false;
  if Failed then
    Exit;
  if isExt(aValue, Exception) then
    Message := Exception(aValue).Message
  else
  if isObject(aValue) and isString(TJSObject(aValue)['message']) then
    Message := String(TJSObject(aValue)['message'])
  else
    Message := String(aValue);
  ShowFatalError('Failed to start WebAssembly: ' + Message + HtmlNL +
    'See the Developer Tools (F12) console for more information.');
end;

function TMyApplication.DoBeforeStart(Sender: TObject;
  ADescriptor: TWebAssemblyStartDescriptor): Boolean;
begin
  { Initialize FJsBridge.InstanceExports, just like
    pas2js/demo/wasienv/button/BrowserButton1.lpr does.
    Initializing FJsBridge makes the CastleInternalJobWeb (on top of Job.JS)
    functional in WebAssembly, which allows WebAssembly to call various
    JS APIs like DOM or WebGL. }
  FJsBridge.InstanceExports := ADescriptor.Exported;

  { Everything is downloaded and compiled, the application starts now.
    The WebAssembly program hides the progress bar after rendering
    the first frame. }
  UpdateProgress(100, 'Starting application...');

  Result := true;
end;

procedure TMyApplication.UpdateProgress(const PercentProgress: Integer; const Info: String);
var
  {LoadingProgressContainer,} LoadingProgressBar, LoadingInfo: TJSHTMLElement;
begin
  // TODO, how to set aria-valuenow?
  // LoadingProgressContainer := Document.getElementById('castle-loading-progress-container') as TJSHTMLElement;
  // if LoadingProgressContainer <> nil then
  //   LoadingProgressContainer.AriaValueNow := PercentProgress;

  LoadingProgressBar := Document.getElementById('castle-loading-progress-bar') as TJSHTMLElement;
  if LoadingProgressBar <> nil then
  begin
    LoadingProgressBar.Style['width'] := IntToStr(PercentProgress) + '%';
  end;

  LoadingInfo := Document.getElementById('castle-loading-info') as TJSHTMLElement;
  if LoadingInfo <> nil then
  begin
    LoadingInfo.InnerHTML := Info;
  end;
end;

procedure TMyApplication.ShowFatalError(const Message: String);
var
  LoadingInfo: TJSHTMLElement;
begin
  Failed := true;
  WriteLn('Fatal error: ' + Message);

  LoadingInfo := Document.getElementById('castle-loading-info') as TJSHTMLElement;
  if LoadingInfo = nil then
    Exit;
  LoadingInfo.InnerHTML := 'Fatal error: ' + HtmlNL + Message;
  { Nice error message style using Bootstrap,
    see https://getbootstrap.com/docs/5.3/customize/color/#colors }
  LoadingInfo.ClassName := LoadingInfo.ClassName +
    ' p-3 text-bg-danger rounded-3';
end;

var
  Application: TMyApplication;
begin
  {$ifdef USE_BROWSER_CONSOLE}
  // customize where BrowserConsole output goes
  ConsoleElementID := 'pas2js-console-output';
  // changing ConsoleStyle doesn't work reliably, old style remains?
  // ConsoleStyle := ''; // we will style it using CSS, not by this
  HookConsole;
  {$endif}

  Application := TMyApplication.Create(nil);
  Application.Initialize; // doesn't do anything by default
  Application.Run;

  WriteLn('Pas2js program finished. (But registered callbacks, like when WebAssembly accesses environment exposed by JS, may still execute our code.)');

  { Important: *Do not* free Application instance here!
    It would make WebAssembly program fail, as it tries to acccess
    memory and the JS application no longer exists.
    This Pas2js application ends very quickly, usually before xxx.wasm
    even starts. }
  //FreeAndNil(Application);
end.
