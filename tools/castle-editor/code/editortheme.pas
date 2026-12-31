{
  Copyright 2026-2026 Michalis Kamburelis.

  This file is part of "Castle Game Engine".

  "Castle Game Engine" is free software; see the file COPYING.md,
  included in this distribution, for details about the copyright.

  "Castle Game Engine" is distributed in the hope that it will be useful,
  but WITHOUT ANY WARRANTY; without even the implied warranty of
  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

  ----------------------------------------------------------------------------
}

{ Editor theme (light / dark), configurable in preferences.

  On Windows (LCL WinAPI widgetset) the dark theme is implemented using
  MetaDarkStyle ( https://github.com/zamtmn/metadarkstyle ).
  We have a copy of MetaDarkStyle sources in
  tools/castle-editor/components/metadarkstyle/ , so that developers
  don't need to get this package themselves, and so that we control
  which MetaDarkStyle version is used with CGE.

  On other platforms, the editor just follows the system theme
  (e.g. GTK theme on Linux) and the setting here is ignored. }
unit EditorTheme;

{$mode objfpc}{$H+}

interface

type
  TEditorTheme = (
    { Follow the system setting (on Windows: "Choose your app mode"
      in Windows settings). }
    etSystem,
    { Always light (standard look of the LCL WinAPI widgetset). }
    etLight,
    { Always dark. }
    etDark
  );

const
  DefaultEditorTheme = etSystem;

  EditorThemeNames: array [TEditorTheme] of String = (
    'system',
    'light',
    'dark'
  );

var
  { Editor theme chosen in preferences.
    Changing it only takes effect after editor restart. }
  PreferredEditorTheme: TEditorTheme = DefaultEditorTheme;

{ Does the current platform support changing the theme by PreferredEditorTheme. }
function EditorThemeSupported: Boolean;

{ Load PreferredEditorTheme from UserConfig and apply it.
  Call this early, before Application.Initialize, before any form is created. }
procedure EditorThemeLoadAndApply;

{ Save PreferredEditorTheme to UserConfig. }
procedure EditorThemeSave;

implementation

uses SysUtils,
  {$ifdef LCLWin32} uDarkStyleParams, uMetaDarkStyle, uDarkStyleSchemes, {$endif}
  {$ifdef LCLGTK2} Gtk2, {$endif}
  CastleConfig, CastleLog;

const
  ConfigKey = 'editor_theme';

function EditorThemeSupported: Boolean;
begin
  Result := {$ifdef LCLWin32} true {$else} false {$endif};
end;

function StrToEditorTheme(const S: String): TEditorTheme;
begin
  for Result := Low(TEditorTheme) to High(TEditorTheme) do
    if SameText(S, EditorThemeNames[Result]) then
      Exit;
  WritelnWarning('Invalid editor theme "%s" in config, using default', [S]);
  Result := DefaultEditorTheme;
end;

procedure EditorThemeLoadAndApply;
begin
  { Note that this loads UserConfig before TChooseProjectForm.FormCreate
    (which loads it again, along with all other settings).
    And we need to set PreferredAppMode early.
    That's OK, UserConfig.Load may be called multiple times. }
  UserConfig.Load;
  PreferredEditorTheme := StrToEditorTheme(
    UserConfig.GetValue(ConfigKey, EditorThemeNames[DefaultEditorTheme]));

  {$ifdef LCLWin32}
  case PreferredEditorTheme of
    etSystem: PreferredAppMode := pamAllowDark;
    etDark  : PreferredAppMode := pamForceDark;
    else Exit; // etLight: do not hook anything, keep standard LCL look
  end;
  uMetaDarkStyle.ApplyMetaDarkStyle(DefaultDark);
  {$endif}

  {$ifdef LCLGTK2}
  { Show combo box drop-downs (e.g. in object inspector) as lists, not menus.
    When the window manager makes the menu even a bit smaller than GTK requested,
    GTK adds scroll arrows to the menu and cuts off the last item.
    Testcase: Niri (using xwayland-satellite) with fractional output scale, like 1.1. }
  gtk_rc_parse_string(
    'style "castle-combo-list" { GtkComboBox::appears-as-list = 1 }' + LineEnding +
    'class "GtkComboBox" style "castle-combo-list"');
  {$endif}
end;

procedure EditorThemeSave;
begin
  UserConfig.SetDeleteValue(ConfigKey,
    EditorThemeNames[PreferredEditorTheme], EditorThemeNames[DefaultEditorTheme]);
end;

end.
