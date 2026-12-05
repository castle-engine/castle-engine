# MetaDarkStyle

Dark theme for LCL applications using the WinAPI (win32/win64) widgetset, on Windows 10 1809 or later.

This is a copy of MetaDarkStyle sources. We keep it here so that developers don't need to get this package themselves, and so that we control which MetaDarkStyle version is used with _Castle Game Engine_.

Used by _Castle Game Engine_ editor when user selects _"Dark"_ or _"Follow System Setting"_ editor theme in _Preferences_. See `tools/castle-editor/code/editortheme.pas`.

- Upstream: https://github.com/zamtmn/metadarkstyle
- Author: Andrey Zubarev and contributors.
- License: LGPL 2.1 or later with static linking exception (same as LCL and Castle Game Engine). See `src/README.md` (upstream README) for full license text.
- Copied version (upstream commit): see `src/upstream_version.txt`.

## Contents

- `src/`: unmodified copy of upstream `src/` (without IDE integration in `src/dsgn/`). Do not modify these files, update them using `update.sh`.

- `update.sh`: Updates `src/` from upstream. Run `./update.sh` to get latest upstream `main`, or `./update.sh <branch-tag-or-commit>`. Then review the changes and test the editor on Windows.

The units are compiled only on Windows (`LCLWin32`), see `editortheme.pas`.

## Why not in a Lazarus package

The editor project (`castle_editor.lpi`) has `components/metadarkstyle/src` in its unit search path. We deliberately don't put these units in the `castle_engine_editor_components` Lazarus package, because that package is installed in Lazarus IDE by engine developers, and the unit names would conflict with the MetaDarkStyle package if someone has it installed too.
