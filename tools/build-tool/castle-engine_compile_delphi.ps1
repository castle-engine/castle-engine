# ----------------------------------------------------------------------------
# PowerShell script to compile build tool with Delphi (msbuild + castle_engine.dproj),
# instead of FPC. Equivalent of castle-engine_compile.ps1.
# ----------------------------------------------------------------------------

# Wie im Original: aus tools/build-tool/ heraus aufrufbar
if (Test-Path castle_engine.dpr) {
  cd ../..
}

# Delphi-Version: 37.0 = Delphi 13, 23.0 = Delphi 12, 22.0 = Delphi 11
$bds      = "C:\Program Files (x86)\Embarcadero\Studio\37.0"
$platform = "Win32"     # oder Win32
$config   = "Release"   # setzt RELEASE;CASTLE_STRICT_CLI (wie -dRELEASE -dCASTLE_STRICT_CLI)

cmd /c "call `"$bds\bin\rsvars.bat`" && msbuild tools\build-tool\castle_engine.dproj /t:Build /p:Config=$config /p:Platform=$platform"
if ($LASTEXITCODE -ne 0) { throw "msbuild fehlgeschlagen (Exitcode $LASTEXITCODE)" }

# Make final exe name with -, not _ .
#Move-Item -Path "tools/build-tool/castle_engine.exe" -Destination "tools/build-tool/castle-engine.exe" -Force
# Make final exe name with -, not _ .
$final = "tools/build-tool/castle-engine.exe"
if (Test-Path $final) { Remove-Item $final -Force }
Move-Item -Path "tools/build-tool/castle_engine.exe" -Destination $final