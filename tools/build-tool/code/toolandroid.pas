{
  Copyright 2014-2025 Michalis Kamburelis.

  This file is part of "Castle Game Engine".

  "Castle Game Engine" is free software; see the file COPYING.md,
  included in this distribution, for details about the copyright.

  "Castle Game Engine" is distributed in the hope that it will be useful,
  but WITHOUT ANY WARRANTY; without even the implied warranty of
  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

  ----------------------------------------------------------------------------
}

{ Compiling, packaging, installing, running on Android. }
unit ToolAndroid;

{$I castleconf.inc}

interface

uses Classes,
  CastleUtils, CastleStringUtils, CastleInternalArchitectures,
  ToolCompile, ToolPackageFormat, ToolProject,
  ToolManifest;

{ Compile (for all possible Android CPUs) Android unit or library.
  When Project <> nil, we assume we compile libraries (one or more .so files),
  and their final names must match Project.AndroidLibraryFile(CPU) for each CPU.

  CompilerOptions.OS andCompilerOptions.CPU are ignored by this routine.
  This routine may modify CompilerOptions contents. }
procedure CompileAndroid(Compiler: TCompiler;
  const Project: TCastleProject;
  const WorkingDirectory, CompileFile: string;
  const CompilerOptions: TCompilerOptions);

{ Android CPU values supported by the current compiler.

  This assumes FPC compiler is used for Android compilation, not Delphi. }
function DetectAndroidCPUS: TCPUS;

{ Convert CPU to an architecture name understood by Android,
  see TARGET_ARCH_ABI at https://developer.android.com/ndk/guides/android_mk . }
function CPUToAndroidArchitecture(const CPU: TCPU): String;

procedure PackageAndroid(const Project: TCastleProject;
  const OS: TOS; const CPUS: TCPUS; const SuggestedPackageMode: TCompilationMode;
  const PackageFormat: TPackageFormatNoDefault; const PackageNameIncludeVersion: Boolean);

{ Install the Android package on a device.

  @param(CPU Used only when Compiler is coDelphi,
    as Delphi output is in a directory specific to CPU.) }
procedure InstallAndroid(const Project: TCastleProject;
  const Compiler: TCompilerDetected; const CPU: TCPU;
  const PackageMode: TCompilationMode;
  const PackageFormat: TPackageFormatNoDefault; const PackageNameIncludeVersion: Boolean);

procedure UnInstallAndroid(const Project: TCastleProject;
  const Compiler: TCompilerDetected; const CPU: TCPU;
  const Mode: TCompilationMode);

procedure RunAndroid(const Project: TCastleProject;
  const Compiler: TCompilerDetected; const CPU: TCPU;
  const Mode: TCompilationMode);

{ Output list of Android devices, like "adb devices" does.
  This detects adb executable and runs it. }
procedure WritelnAndroidDevices;

implementation

uses SysUtils, DOM, XMLWrite,
  CastleUriUtils, CastleXmlUtils, CastleLog, CastleFilesUtils, CastleImages,
  CastleInternalTools,
  ToolEmbeddedImages, ToolFPCVersion, ToolCommonUtils, ToolUtils,
  ToolServicesOperations, ToolProcessRun;

var
  DetectAndroidCPUSCached: TCPUS;

function DetectAndroidCPUS: TCPUS;
begin
  if DetectAndroidCPUSCached = [] then
  begin
    DetectAndroidCPUSCached := [Arm];
    if FPCVersion.AtLeast(3, 2, 0) then
      Include(DetectAndroidCPUSCached, Aarch64)
    else
      WritelnWarning('FPC version ' + FPCVersion.ToString + ' does not support compiling for 64-bit Android (Aarch64). Resulting APK will only support 32-bit Android devices.');
  end;
  Result := DetectAndroidCPUSCached;
end;

procedure CompileAndroid(Compiler: TCompiler;
  const Project: TCastleProject;
  const WorkingDirectory, CompileFile: string;
  const CompilerOptions: TCompilerOptions);
var
  CPU: TCPU;
begin
  FinishDetectingCompiler(Compiler);
  case Compiler of
    coDelphi:
      begin
        { With Delphi, we just compile the CompileFile (which is a normal
          program DPR) for Android/aarch64. }
        CompilerOptions.OS := Android;
        CompilerOptions.CPU := Aarch64;
        Compile(Compiler, WorkingDirectory, CompileFile, CompilerOptions);
      end;
    coFpc:
      begin
        for CPU in DetectAndroidCPUS do
        begin
          CompilerOptions.OS := Android;
          CompilerOptions.CPU := CPU;
          Compile(Compiler, WorkingDirectory, CompileFile, CompilerOptions);
          if Project <> nil then
          begin
            CheckRenameFile(Project.AndroidLibraryFile(cpuNone), Project.AndroidLibraryFile(CPU));
            Writeln('Compiled library for Android in ', Project.AndroidLibraryFile(CPU, false));
          end;
        end;
      end;
    else raise EInternalError.Create('CompileAndroid: Compiler unexpected');
  end;
end;

const
  PackageModeToName: array [TCompilationMode] of string = (
    'release',
    'release' { no valgrind support for Android },
    'debug');

function CPUToAndroidArchitecture(const CPU: TCPU): String;
begin
  case CPU of
    { The armeabi-v7a is our proper platform, with hard floats.
      See https://developer.android.com/ndk/guides/application_mk.html
      and http://stackoverflow.com/questions/24948008/linking-so-file-within-android-ndk
      and *do not* confuse this with (removed now) armeabi-v7a-hard ABI:
      https://android.googlesource.com/platform/ndk/+show/353e653824b79c43b948429870d0abeedebde386/docs/HardFloatAbi.md
    }
    arm    : Result := 'armeabi-v7a';
    aarch64: Result := 'arm64-v8a';
    i386   : Result := 'x86';
    x86_64 : Result := 'x86_64';
    else raise Exception.CreateFmt('Android does not support CPU "%s"', [CPUToString(CPU)]);
  end;
end;

function Capitalize(const S: string): string;
begin
  Result := S;
  if Result <> '' then
    Result := AnsiUpperCase(Result[1]) + SEnding(Result, 2);
end;

{ Try to find ExeName executable.
  If not found -> exception (if Required) or return '' (if not Required). }
function FinishExeSearch(const ExeName, BundleName, EnvVarName: string;
  const Required: boolean): string;
begin
  { try to find on $PATH }
  Result := FindExe(ExeName);
  { fail if still not found }
  if Required and (Result = '') then
    raise Exception.Create('Cannot find "' + ExeName + '" executable on $PATH, or within $' + EnvVarName + '. Install Android ' + BundleName + ' and make sure that "' + ExeName + '" executable is on $PATH, or that $' + EnvVarName + ' environment variable is set correctly.');
end;

{ Try to find "adb" tool executable.
  If not found -> exception (if Required) or return '' (if not Required). }
function AdbExe(const Required: boolean = true): string;
const
  ExeName = 'adb';
  BundleName = 'SDK';
  EnvVarName1 = 'ANDROID_HOME';
  EnvVarName2 = 'ANDROID_SDK_ROOT';
var
  Env: string;
begin
  Result := '';
  { Try to find in $ANDROID_SDK_ROOT or $ANDROID_HOME.
    Note: For a while, ANDROID_HOME for deprecated and ANDROID_SDK_ROOT
    recommended.
    Then, ANDROID_SDK_ROOT was deprecated and now ANDROID_HOME is recommended.
    See
    - official docs:
      https://developer.android.com/tools/variables?hl=en
      https://developer.android.com/tools?hl=en
    - other software also adjusting:
      https://github.com/apache/cordova-android/issues/1425
      https://github.com/bazelbuild/bazel/issues/13612
  }
  Env := GetEnvironmentVariable(EnvVarName1);
  if Env = '' then
    GetEnvironmentVariable(EnvVarName2);
  if Env <> '' then
  begin
    Result := AddExeExtension(InclPathDelim(Env) + 'platform-tools' + PathDelim + ExeName);
    if not RegularFileExists(Result) then
      Result := '';
  end;
  { try to find on $PATH }
  if Result = '' then
    Result := FinishExeSearch(ExeName, BundleName, EnvVarName1, Required);
end;

{ Filename (without any leading path) of the Android output (APK, AAB) file. }
function AndroidPackageFile(const Project: TCastleProject;
  const Mode: TCompilationMode;
  const PackageFormat: TPackageFormatNoDefault;
  const PackageNameIncludeVersion: Boolean): String;
begin
  Result := Project.Name;
  if PackageNameIncludeVersion and (Project.Version.DisplayValue <> '') then
    Result := Result + ('-' + Project.Version.DisplayValue);
  Result := Result + ('-android' + '-' + PackageModeToName[Mode]);
  case PackageFormat of
    pfAndroidApk:
      Result := Result + ('.apk');
    pfAndroidAppBundle:
      Result := Result + ('.aab');
    else
      raise Exception.Create('Unexpected PackageFormat in for Android: ' + PackageFormatToString(PackageFormat));
  end;
end;

procedure PackageAndroid(const Project: TCastleProject;
  const OS: TOS; const CPUS: TCPUS; const SuggestedPackageMode: TCompilationMode;
  const PackageFormat: TPackageFormatNoDefault; const PackageNameIncludeVersion: Boolean);
var
  AndroidProjectPath: string;

  { Some utility procedures PackageXxx below.
    They work just like Xxx, but target filename should not contain
    prefix AndroidProjectPath. They avoid overwriting stuff
    already existing (in case multiple services
    contain the same path inside), but warn about it. }

  procedure PackageCheckForceDirectories(const Dirs: string);
  begin
    CheckForceDirectories(AndroidProjectPath + Dirs);
  end;

  procedure PackageSaveImage(const Image: TCastleImage; const FileName: string);
  begin
    PackageCheckForceDirectories(ExtractFilePath(FileName));
    if not RegularFileExists(AndroidProjectPath + FileName) then
      SaveImage(Image, FilenameToUriSafe(AndroidProjectPath + FileName))
    else
      WritelnWarning('Android', 'Android package file specified by multiple services: ' + FileName);
  end;

  procedure PackageSmartCopyFile(const FileFrom, FileTo: string);
  begin
    PackageCheckForceDirectories(ExtractFilePath(FileTo));
    if not RegularFileExists(AndroidProjectPath + FileTo) then
      SmartCopyFile(FileFrom, AndroidProjectPath + FileTo)
    else
      WritelnWarning('Android', 'Android package file specified by multiple services: ' + FileTo);
  end;

{
  procedure PackageStringToFile(const FileTo, Contents: string);
  begin
    if not RegularFileExists(AndroidProjectPath + FileTo) then
    begin
      PackageCheckForceDirectories(ExtractFilePath(FileTo));
      StringToFile(FileTo, Contents);
    end else
      WritelnWarning('Android package file specified by multiple services: ' + FileTo);
  end;
}

  { Generate files for Android project from templates. }
  procedure GenerateFromTemplates;
  var
    TemplatePath: string;
  begin
    { Add Android project core directory.
      We used to have a choice here (base or integrated),
      but now it's always integrated. }
    TemplatePath := 'android/integrated/';
    Project.ExtractTemplate(TemplatePath, AndroidProjectPath);
  end;

  { Generate files for Android project from templates, adding services. }
  procedure GenerateServicesFromTemplates;

    procedure ExtractService(const ServiceName: string);
    var
      TemplatePath: string;
    begin
      TemplatePath := 'android/services/' + ServiceName;
      Project.ExtractTemplate(TemplatePath, AndroidProjectPath);
    end;

  var
    I: Integer;
  begin
    { add declared services }
    for I := 0 to Project.AndroidServices.Count - 1 do
      ExtractService(Project.AndroidServices[I].Name);

    { add automatic services }
    if (depSound in Project.Dependencies) and
       not Project.AndroidServices.HasService('sound') then
      ExtractService('sound');
    if (depOggVorbis in Project.Dependencies) and
       not Project.AndroidServices.HasService('ogg_vorbis') then
      ExtractService('ogg_vorbis');
    if (depFreeType in Project.Dependencies) and
       not Project.AndroidServices.HasService('freetype') then
      ExtractService('freetype');
    if (depPng in Project.Dependencies) and
       not Project.AndroidServices.HasService('png') then
      ExtractService('png');
    if (depHttps in Project.Dependencies) and
       not Project.AndroidServices.HasService('download_urls') then
      ExtractService('download_urls');
  end;

  procedure GenerateIcons;
  var
    Icon: TCastleImage;

    procedure SaveResized(const Size: Integer; const S: string);
    var
      R: TCastleImage;
      Dir: string;
    begin
      R := Icon.MakeResized(Size, Size, BestInterpolation);
      try
        Dir := 'app' + PathDelim + 'src' + PathDelim + 'main' + PathDelim +
               'res' + PathDelim + 'mipmap-' + S + 'dpi';
        PackageSaveImage(R, Dir + PathDelim + 'ic_launcher.png');
      finally FreeAndNil(R) end;
    end;

  begin
    Icon := Project.Icons.FindReadable;
    if Icon = nil then
    begin
      WritelnWarning('Icon', 'No icon in a format readable by our engine (for example, png or jpg) is specified in CastleEngineManifest.xml. Using default icon.');
      Icon := DefaultIcon;
    end;
    try
      SaveResized(48, 'm');
      SaveResized(72, 'h');
      SaveResized(96, 'xh');
      SaveResized(144, 'xxh');
    finally
      if Icon = DefaultIcon then
        Icon := nil else
        FreeAndNil(Icon);
    end;
  end;

  procedure GenerateAssets;
  begin
    Project.CopyData(AndroidProjectPath +
      'app' + PathDelim +
      'src' + PathDelim +
      'main' + PathDelim +
      'assets',
      cpAndroid);
  end;

  { WriteXMLFile to a filename. Delphi DOM compatibility (XMLWrite)
    has only the TStream overload. }
  procedure WriteXmlToFile(const Doc: TXMLDocument; const FileName: String);
  var
    F: TFileStream;
  begin
    F := TFileStream.Create(FileName, fmCreate);
    try
      WriteXMLFile(Doc, F);
    finally FreeAndNil(F) end;
  end;

  procedure GenerateLocalization;
  var
    LocalizedAppName: TLocalizedAppName;
    Doc: TXMLDocument;
    RootNode, StringNode: TDOMNode;
    I: TXMLElementIterator;
    Language, StringsPath: String;
  begin
    if Project.LocalizedAppNames = nil then Exit;

    //Change default app_name to translatable:
    StringsPath := AndroidProjectPath + 'app' + PathDelim +'src' + PathDelim + 'main' + PathDelim + 'res' + PathDelim + 'values' + PathDelim + 'strings.xml';
    URLReadXML(Doc, StringsPath);
    try
      I := Doc.DocumentElement.ChildrenIterator;
      try
        while I.GetNext do
          if (I.Current.TagName = 'string') and (I.Current.AttributeString('name') = 'app_name') then
          begin
            I.Current.AttributeSet('translatable', 'true');
            Break; //There can only be one string 'app_name', so we don't need to continue the loop.
          end;
      finally
        I.Free;
      end;

      WriteXmlToFile(Doc, StringsPath);
    finally
      Doc.Free;
    end;

    //Write strings for every chosen language:
    for LocalizedAppName in Project.LocalizedAppNames do
    begin
      Doc := TXMLDocument.Create;
      try
        RootNode := Doc.CreateElement('resources');
        Doc.Appendchild(RootNode);
        RootNode:= Doc.DocumentElement;

        StringNode := Doc.CreateElement('string');
        TDOMElement(StringNode).AttributeSet('name', 'app_name');
        {$ifdef FPC}
        StringNode.AppendChild(Doc.CreateTextNode(UTF8Decode(LocalizedAppName.AppName)));
        {$else}
        { Delphi DOM compatibility unit has no CreateTextNode.
          Setting TextContent of an element sets its text content. }
        StringNode.TextContent := LocalizedAppName.AppName;
        {$endif}
        RootNode.AppendChild(StringNode);

        if LocalizedAppName.Language = 'default' then
          Language := ''
        else
          Language := '-' + LocalizedAppName.Language;

        StringsPath := AndroidProjectPath + 'app' + PathDelim +'src' + PathDelim + 'main' + PathDelim + 'res' + PathDelim +
                                            'values' + Language + PathDelim + 'strings.xml';

        CheckForceDirectories(ExtractFilePath(StringsPath));
        WriteXmlToFile(Doc, StringsPath);
      finally
        Doc.Free;
      end;
    end;
  end;

{$ifdef weg}
  procedure GenerateLocalization;
  var
    LocalizedAppName: TLocalizedAppName;
    Doc: TXMLDocument;
    RootNode, StringNode: TDOMNode;
    I: TXMLElementIterator;
    Language, StringsPath: String;
  begin
//    if not Assigned(Project.LocalizedAppNames) then Exit;
    if Project.LocalizedAppNames = NIL then Exit;

    //Change default app_name to translatable:
    StringsPath := AndroidProjectPath + 'app' + PathDelim +'src' + PathDelim + 'main' + PathDelim + 'res' + PathDelim + 'values' + PathDelim + 'strings.xml';
    URLReadXML(Doc, StringsPath);
    try
      I := Doc.DocumentElement.ChildrenIterator;
      try
        while I.GetNext do
          if (I.Current.TagName = 'string') and (I.Current.AttributeString('name') = 'app_name') then
          begin
            I.Current.AttributeSet('translatable', 'true');
            Break; //There can only be one string 'app_name', so we don't need to continue the loop.
          end;
      finally
        I.Free;
      end;

      WriteXMLFile(Doc, StringsPath);
    finally
      Doc.Free;
    end;

    //Write strings for every chosen language:
    for LocalizedAppName in Project.LocalizedAppNames do
    begin
      Doc := TXMLDocument.Create;
      try
        RootNode := Doc.CreateElement('resources');
        Doc.Appendchild(RootNode);
        RootNode:= Doc.DocumentElement;

        StringNode := Doc.CreateElement('string');
        TDOMElement(StringNode).AttributeSet('name', 'app_name');
        StringNode.AppendChild(Doc.CreateTextNode(UTF8Decode(LocalizedAppName.AppName)));
        RootNode.AppendChild(StringNode);

        if LocalizedAppName.Language = 'default' then
          Language := ''
        else
          Language := '-' + LocalizedAppName.Language;

        StringsPath := AndroidProjectPath + 'app' + PathDelim +'src' + PathDelim + 'main' + PathDelim + 'res' + PathDelim +
                                            'values' + Language + PathDelim + 'strings.xml';

        CheckForceDirectories(ExtractFilePath(StringsPath));
        WriteXMLFile(Doc, StringsPath);
      finally
        Doc.Free;
      end;
    end;
  end;
{$endif}

  procedure GenerateLibrary;
  var
    CPU: TCPU;
    JniPath, LibraryWithoutCPU, LibraryFileName: String;
  begin
    JniPath := 'app' + PathDelim + 'src' + PathDelim + 'main' + PathDelim +
      { Place precompiled libs in jniLibs/ .
        This is where precompiled native libs should be, according to
        https://developer.android.com/studio/projects/gradle-external-native-builds . }
      'jniLibs' + PathDelim;
    LibraryWithoutCPU := ExtractFileName(Project.AndroidLibraryFile(cpuNone));

    for CPU in CPUS do
    begin
      LibraryFileName := Project.AndroidLibraryFile(CPU);
      PackageSmartCopyFile(LibraryFileName,
        JniPath + CPUToAndroidArchitecture(CPU) + PathDelim + LibraryWithoutCPU);
    end;
  end;

var
  KeyStore, KeyAlias, KeyStorePassword, KeyAliasPassword: string;

  procedure CalculateSigningProperties(var PackageMode: TCompilationMode);
  const
    SigningPropertiesFile = 'AndroidSigningProperties.txt';
    WWW = 'https://castle-engine.io/android_faq#_signing_a_release_apk_aab';
    MissingSigningSuffix =
      '  See ' + WWW + ' for documentation how to create and use keys to sign release Android APK / AAB.' + NL +
      '  Falling back to creating debug apk.';
    MissingSigningInfo =
      'Key information (key.store, key.alias, key.store.password, key.alias.password) to sign release Android package not found inside "' + SigningPropertiesFile + '" file.' + NL +
      MissingSigningSuffix;
    MissingSigningFile =
      'Information about the keys to sign release Android package not found, because "' + SigningPropertiesFile + '" file does not exist.' + NL +
      MissingSigningSuffix;

    procedure LoadSigningProperties(const FileName: string);
    var
      S: TStringList;
    begin
      S := TStringList.Create;
      try
        S.LoadFromFile(FileName);
        if (PackageMode <> cmDebug) and (
            (S.IndexOfName('key.store') = -1) or
            (S.IndexOfName('key.alias') = -1) or
            (S.IndexOfName('key.store.password') = -1) or
            (S.IndexOfName('key.alias.password') = -1)) then
        begin
          WritelnWarning('Android', MissingSigningInfo);
          PackageMode := cmDebug;
        end;
        if PackageMode <> cmDebug then
        begin
          KeyStore := S.Values['key.store'];
          KeyAlias := S.Values['key.alias'];
          KeyStorePassword := S.Values['key.store.password'];
          KeyAliasPassword := S.Values['key.alias.password'];

          (*
          Project.AndroidSigningConfig :=
            'signingConfigs {' + NL +
            '    release {' + NL +
            '        storeFile file("' + KeyStore + '")' + NL +
            '        storePassword "' + KeyStorePassword + '"' + NL +
            '        keyAlias "' + KeyAlias + '"' + NL +
            '        keyPassword "' + KeyAliasPassword + '"' + NL +
            '    }' + NL +
            '}' + NL;
          Project.AndroidSigningConfigDeclare := 'signingConfig signingConfigs.release';

          This fails with gradle error
          (as of 'com.android.tools.build:gradle-experimental:0.7.0' ; did not try with later versions)

            * Where:
            Build file '/tmp/castle-engine157085/app/build.gradle' line: 26
            * What went wrong:
            A problem occurred configuring project ':app'.
            > Exception thrown while executing model rule: android { ... } @ app/build.gradle line 4, column 5 > named(release)
               > Attempt to read a write only view of model of type 'org.gradle.model.ModelMap<com.android.build.gradle.managed.BuildType>' given to rule 'android { ... } @ app/build.gradle line 4, column 5'

          See
          https://code.google.com/p/android/issues/detail?id=182249
          http://stackoverflow.com/questions/32109501/adding-release-keys-in-the-experimental-gradle-plugin-for-android

          We use simpler solution now, from the bottom of
          https://plus.googleapis.com/+JoakimEngstr%C3%B6mJ/posts/NY3JUkz5dPP
          See also
          http://www.tinmith.net/wayne/blog/2014/08/gradle-sign-command-line.htm
          *)
        end;
      finally FreeAndNil(S) end;
    end;

  begin
    KeyStore := '';
    KeyAlias := '';
    KeyStorePassword := '';
    KeyAliasPassword := '';
    if RegularFileExists(Project.Path + SigningPropertiesFile) then
    begin
      LoadSigningProperties(Project.Path + SigningPropertiesFile);
    end else
    if PackageMode <> cmDebug then
    begin
      WritelnWarning('Android', MissingSigningFile);
      PackageMode := cmDebug;
    end;
  end;

  { Run Gradle to actually build the final apk. }
  procedure RunGradle(const PackageMode: TCompilationMode);
  var
    Args: TCastleStringList;
  begin
    Args := TCastleStringList.Create;
    try
      case PackageFormat of
        pfAndroidApk:
          Args.Add('assemble' + Capitalize(PackageModeToName[PackageMode]));
        pfAndroidAppBundle:
          Args.Add(':app:bundle' + Capitalize(PackageModeToName[PackageMode]));
        else
          raise Exception.Create('Unexpected PackageFormat in PackageAndroid: ' + PackageFormatToString(PackageFormat));
      end;
      if not Verbose then
        Args.Add('--quiet');
      if PackageMode <> cmDebug then
      begin
        Args.Add('-Pandroid.injected.signing.store.file=' + KeyStore);
        Args.Add('-Pandroid.injected.signing.store.password=' + KeyStorePassword);
        Args.Add('-Pandroid.injected.signing.key.alias=' + KeyAlias);
        Args.Add('-Pandroid.injected.signing.key.password=' + KeyAliasPassword);
      end;

      {$ifdef MSWINDOWS}
      ExecuteCommandSimple(AndroidProjectPath, AndroidProjectPath + 'gradlew.bat', Args.ToArray);
      {$else}
      if RegularFileExists(AndroidProjectPath + 'gradlew') then
      begin
        Args.Insert(0, './gradlew');
        ExecuteCommandSimple(AndroidProjectPath, 'bash', Args.ToArray);
      end else
      begin
        Writeln('Local Gradle wrapper ("gradlew") not found, so we will call the Gradle on $PATH.');
        Writeln('Make sure you have installed Gradle (e.g. from the Debian "gradle" package), in a version compatible with the Android Gradle plugin (see https://developer.android.com/studio/releases/gradle-plugin.html#updating-gradle ).');
        ExecuteCommandSimple(AndroidProjectPath, 'gradle', Args.ToArray);
      end;
      {$endif}
    finally FreeAndNil(Args) end;
  end;

var
  PackageName: String;
  PackageMode: TCompilationMode;
  AndroidProjectPathNoDelim, RandomAndroidProjectPath: String;
  ServiceManifests: TServiceManifestList;
begin
  { calculate clean AndroidProjectPath }
  AndroidProjectPathNoDelim := TempOutputPath(Project.Path) +
    'android' + PathDelim + 'project';
  AndroidProjectPath := AndroidProjectPathNoDelim + PathDelim;
  if DirectoryExists(AndroidProjectPath) then
  try
    RemoveNonEmptyDir(AndroidProjectPath);
  except
    on E: ERemoveFailed do
    begin
      RandomAndroidProjectPath := AndroidProjectPathNoDelim + '-old-' + IntToStr(Random(1000000));
      WritelnWarning('Removing "%s" failed with error: %s. As a workaround we will try to rename the directory to new random name "%s".', [
        AndroidProjectPath,
        E.Message,
        RandomAndroidProjectPath
      ]);
      if not RenameFile(
        AndroidProjectPathNoDelim,
        RandomAndroidProjectPath) then
      begin
        raise ERemoveFailed.CreateFmt('Cannot remove or rename the directory "%s". Some application has "locked" it -- try to kill processes, like Android tools and Gradle daemon, that possibly keep this directory open. Then remove this directory manually and retry.', [
          AndroidProjectPathNoDelim
        ]);
      end;
    end;
  end;

  PackageMode := SuggestedPackageMode;

  CalculateSigningProperties(PackageMode);

  ServiceManifests := LoadServices(Project.AndroidServices, 'castle-data:/android/services/');
  try
    { Services may raise the min SDK version, this must be known before
      GenerateFromTemplates expands ANDROID_MIN_SDK_VERSION. }
    ApplyServicesAndroidMinSdkVersion(Project, ServiceManifests);
    GenerateFromTemplates;
    GenerateServicesFromTemplates;
    PackageServices(Project, ServiceManifests, AndroidProjectPath);
  finally FreeAndNil(ServiceManifests) end;
  GenerateIcons;
  GenerateAssets;
  GenerateLocalization;
  GenerateLibrary;
  RunGradle(PackageMode);

  PackageName := AndroidPackageFile(Project, PackageMode, PackageFormat, PackageNameIncludeVersion);
  case PackageFormat of
    pfAndroidApk:
      begin
        CheckRenameFile(AndroidProjectPath + 'app' + PathDelim +
          'build' +  PathDelim +
          'outputs' + PathDelim +
          'apk' + PathDelim +
          PackageModeToName[PackageMode] + PathDelim +
          'app-' + PackageModeToName[PackageMode] + '.apk',
          Project.OutputPath + PackageName);
      end;
    pfAndroidAppBundle:
      begin
        CheckRenameFile(AndroidProjectPath + 'app' + PathDelim +
          'build' +  PathDelim +
          'outputs' + PathDelim +
          'bundle' + PathDelim +
          PackageModeToName[PackageMode] + PathDelim +
          'app-' + PackageModeToName[PackageMode] + '.aab',
          Project.OutputPath + PackageName);
      end;
    else
      raise Exception.Create('Unexpected PackageFormat in PackageAndroid: ' + PackageFormatToString(PackageFormat));
  end;

  Writeln('Build ' + PackageName);
end;

{ Android application id (the "package" in AndroidManifest.xml).

  With FPC, we generate the manifest using qualified_name.

  With Delphi, the id is determined by the "package" key in Delphi project
  options ("Version Info"), it's not synchronized with qualified_name.
  So we read the manifest that Delphi generated. }
function AndroidApplicationId(const Project: TCastleProject;
  const Compiler: TCompilerDetected; const CPU: TCPU;
  const Mode: TCompilationMode): String;
var
  ManifestFile: String;
  Doc: TXMLDocument;
begin
  case Compiler of
    coFpc: Result := Project.QualifiedName;
    coDelphi:
      begin
        ManifestFile := Project.DelphiAndroidOutputPath(CPU, Mode) + 'AndroidManifest.xml';
        if not RegularFileExists(ManifestFile) then
          raise Exception.CreateFmt('Cannot find "%s". Package the project first (using "Deploy" from Delphi IDE or command-line "castle-engine package") for the same platform and mode (--mode=%s).', [
            ManifestFile,
            ModeToString(Mode)
          ]);
        URLReadXML(Doc, FilenameToUriSafe(ManifestFile));
        try
          Result := Doc.DocumentElement.AttributeString('package');
        finally FreeAndNil(Doc) end;
        if Result <> Project.QualifiedName then
          WritelnWarning('Android', Format('Application id in Delphi project is "%s", different than qualified_name "%s" in CastleEngineManifest.xml. We recommend to set the same id in Delphi project options, in "Version Info", "package" key.', [
            Result,
            Project.QualifiedName
          ]));
      end;
    else raise EInternalError.Create('AndroidApplicationId: Compiler unexpected');
  end;
end;

procedure InstallAndroid(const Project: TCastleProject;
  const Compiler: TCompilerDetected; const CPU: TCPU;
  const PackageMode: TCompilationMode;
  const PackageFormat: TPackageFormatNoDefault; const PackageNameIncludeVersion: Boolean);
var
  PackageName, ApplicationId: string;
begin
  case Compiler of
    coFpc:
      PackageName := Project.OutputPath +
        AndroidPackageFile(Project, PackageMode, PackageFormat, PackageNameIncludeVersion);
    coDelphi:
      begin
        if PackageFormat <> pfAndroidApk then
          raise Exception.Create('Installing Android package other than APK is not implemented with Delphi');
        PackageName := Project.DelphiAndroidApkFile(CPU, PackageMode);
      end;
    else raise EInternalError.Create('InstallAndroid: Compiler unexpected');
  end;
  if not RegularFileExists(PackageName) then
    raise Exception.CreateFmt('No Android package found: "%s"', [PackageName]);

  { Uninstall and then install, instead of calling "install -r",
    to avoid failures because apk signed with different keys (debug vs release). }

  ApplicationId := AndroidApplicationId(Project, Compiler, CPU, PackageMode);
  Writeln('Reinstalling application identified as "' + ApplicationId + '".');
  Writeln('If this fails, an often cause is that a previous development version of the application, signed with a different key, remains on the device. In this case uninstall it first by "castle-engine uninstall --target=android" or "adb uninstall ' + ApplicationId + '". Note that it will clear your UserConfig data, unless you pass -k to "adb".');
  Flush(Output); // don't mix output with adb output
  ExecuteCommandSimple(AdbExe, ['install', '-r', PackageName]);
  Writeln('Install successful.');
end;

procedure UnInstallAndroid(const Project: TCastleProject;
  const Compiler: TCompilerDetected; const CPU: TCPU;
  const Mode: TCompilationMode);
var
  ApplicationId: String;
begin
  ApplicationId := AndroidApplicationId(Project, Compiler, CPU, Mode);
  Writeln('Uninstalling Android application identified as "' + ApplicationId + '".');
  ExecuteCommandSimple(AdbExe, ['uninstall', ApplicationId]);
  Writeln('Uninstall successful.');
end;

procedure RunAndroid(const Project: TCastleProject;
  const Compiler: TCompilerDetected; const CPU: TCPU;
  const Mode: TCompilationMode);
var
  ActivityName, LogTag: string;
begin
  case Compiler of
    coFpc: ActivityName := 'io.castleengine.MainActivity';
    coDelphi: ActivityName := 'com.embarcadero.firemonkey.FMXNativeActivity';
    else raise EInternalError.Create('RunAndroid: Compiler unexpected');
  end;
  ExecuteCommandSimple(AdbExe, ['shell', 'am', 'start',
    '-a', 'android.intent.action.MAIN',
    '-n', AndroidApplicationId(Project, Compiler, CPU, Mode) + '/' + ActivityName ]);
  Writeln('Android application successfully started.');

  LogTag := Copy(Project.Name, 1, MaxAndroidTagLength);

  Writeln('Running "adb logcat -s ' + LogTag + ':V" (so we assume your ApplicationName is "' + Project.Name + '").');
  Flush(Output); // flush, otherwise it would not appear before "adb logcat" output

  { Initial implementation run this through ExecuteProcess,
    because we don't want to capture output,
    we want to immediately pass it to user.

    Later implementation relies on ExecuteCommandSimple, this way
    we pass new ChildProcessId to EditorUtils, since it writelns the magic string
    'Castle Game Engine Internal: ProcessID: ...' . And passing this
    ChildProcessId to EditorUtils allows better behavior when using "Stop"
    in CGE editor that runs Android application:

    1. Without it, it seems that killing "castle-engine run" doesn't kill "adb logcat...",
      it is left running in the background (and wasting resources).

    2. Moreover, actually CGE editor would have wrong ChildProcessId,
      leftover from previous ADB execution that started the execution.
      We could introduce a new magic message like
      'Stopped: Castle Game Engine Internal: ProcessID: ...'
      but it would not solve issue AD 1 above.
  }
  //ExecuteProcess(AdbExe, ['logcat', '-s', LogTag + ':V']);
  ExecuteCommandSimple(AdbExe, ['logcat', '-s', LogTag + ':V']);
end;

procedure WritelnAndroidDevices;
begin
  Writeln('Detecting Android devices:');
  ExecuteCommandSimple(AdbExe, ['devices']);
end;

end.
