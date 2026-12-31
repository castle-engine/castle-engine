{
  Copyright 2010-2023 Michalis Kamburelis.

  This file is part of "Castle Game Engine".

  "Castle Game Engine" is free software; see the file COPYING.md,
  included in this distribution, for details about the copyright.

  "Castle Game Engine" is distributed in the hope that it will be useful,
  but WITHOUT ANY WARRANTY; without even the implied warranty of
  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

  ----------------------------------------------------------------------------
}

{ Property and component editors using LCL and internal to CGE editor. }
unit CastleEditorPropEdits;

{$I castleconf.inc}

interface

uses Classes, PropEdits, Forms, CastleColors, CastleTransform, CastlePropEdits;

{$define read_interface}
{$I castleeditorpropedits_color.inc}
{$I castleeditorpropedits_physics_layer.inc}
{$undef read_interface}

procedure Register;

implementation

uses // FPC and LCL units
  SysUtils, TypInfo, Controls,
  // Lazarus design-time (IDE) units
  ComponentEditors,
  // CGE units
  FormCastleColorPicker, FormLayerCollisionsPropertyEditor,
  FormPhysicsLayerNamesPropertyEditor, CastleStringUtils, CastleClassUtils,
  CastleGLImages;

{$define read_implementation}
{$I castleeditorpropedits_color.inc}
{$I castleeditorpropedits_physics_layer.inc}
{$I castleeditorpropedits_enum.inc}

procedure Register;
begin
  RegisterPropertyEditorMapper({$ifdef FPC}@{$endif} CastleEnumEditorMapper);

  RegisterPropertyEditor(TypeInfo(TCastleColorPersistent), nil, '',
    TCastleColorPropertyEditor);
  RegisterPropertyEditor(TypeInfo(TCastleColorRGBPersistent), nil, '',
    TCastleColorRGBPropertyEditor);

  RegisterPropertyEditor(TypeInfo(TPhysicsLayer), nil,  '',
    TPhysicsLayerPropertyEditor);
  RegisterPropertyEditor(TypeInfo(TCastleLayerCollisions), nil,  '',
    TPhysicsLayerCollisionsPropertyEditor);
  RegisterPropertyEditor(TypeInfo(TCastleLayerNames), nil, '',
    TPhysicsLayerNamesPropertyEditor);
end;

end.
