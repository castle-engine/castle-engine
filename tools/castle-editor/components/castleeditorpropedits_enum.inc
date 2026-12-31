{%MainUnit castleeditorpropedits.pas}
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

{ Property editor for enumerated types, showing values in the declaration order. }

{$ifdef read_implementation}

type
  { Property editor for enumerated types that shows values in the order
    in which they are declared, unlike LCL TEnumPropertyEditor
    that sorts them alphabetically. }
  TCastleEnumPropertyEditor = class(TEnumPropertyEditor)
  public
    function GetAttributes: TPropertyAttributes; override;
  end;

function TCastleEnumPropertyEditor.GetAttributes: TPropertyAttributes;
begin
  Result := inherited GetAttributes - [paSortList];
end;

{ Use TCastleEnumPropertyEditor for every property instead of LCL
  TEnumPropertyEditor.
  This way we handle all enumerated types, also from the custom components
  in user projects, without the need to list them all.

  Note: We use this in a hacky way:
  Instead of doing "Result := TCastleEnumPropertyEditor" at the last line,
  we do "RegisterPropertyEditor(..., TCastleEnumPropertyEditor)" instead.
  That's because of LCL bug since 2024
  ( https://gitlab.com/freepascal.org/lazarus/lazarus/-/commit/32baef49e0dd3a91b01de3577deeb4a568c97b94 ),
  LCL calls but then ignores the mapper result.

  We submitted fix as
  https://gitlab.com/freepascal.org/lazarus/lazarus/-/merge_requests/901
}
function CastleEnumEditorMapper(Obj: TPersistent;
  PropInfo: PPropInfo): TPropertyEditorClass;
begin
  Result := nil;
  if (PropInfo^.PropType^.Kind = tkEnumeration) and
     (GetEditorClass(PropInfo^.Name, PropInfo^.PropType, Obj) = TEnumPropertyEditor) then
    RegisterPropertyEditor(PropInfo^.PropType, nil, '', TCastleEnumPropertyEditor);
    // Once the bug is fixed in all LCL versions supportted, this should be:
    // Result := TCastleEnumPropertyEditor;
end;

{$endif read_implementation}
