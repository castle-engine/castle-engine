{%MainUnit castlepropedits.pas}
{
  Copyright 2010-2026 Michalis Kamburelis.

  This file is part of "Castle Game Engine".

  "Castle Game Engine" is free software; see the file COPYING.md,
  included in this distribution, for details about the copyright.

  "Castle Game Engine" is distributed in the hope that it will be useful,
  but WITHOUT ANY WARRANTY; without even the implied warranty of
  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

  ----------------------------------------------------------------------------
}

{ Property editors for animation names:
  - TCastleSceneCore.AutoAnimation,
  - TCastleThirdPersonNavigation.AnimationXxx,
  - TCastleMoveAttack.AnimationXxx
}

const
  AnimationNamePropAttributes =
    [paMultiSelect, paValueList, paSortList, paRevertable];

{ TSceneAutoAnimationPropertyEditor ------------------------------------------ }

type
  { Property editor to select an animation on TCastleSceneCore. }
  TSceneAutoAnimationPropertyEditor = class(TStringPropertyEditor)
  public
    function GetAttributes: TPropertyAttributes; override;
    procedure GetValues(Proc: TGetStrProc); override;
  end;

function TSceneAutoAnimationPropertyEditor.GetAttributes: TPropertyAttributes;
begin
  Result := AnimationNamePropAttributes;
end;

procedure TSceneAutoAnimationPropertyEditor.GetValues(Proc: TGetStrProc);
var
  Scene: TCastleSceneCore;
  S: String;
begin
  Proc('');
  Scene := GetComponent(0) as TCastleSceneCore;
  for S in Scene.AnimationsList do
    Proc(S);
end;

{ TThirdPersonAnimationPropertyEditor ------------------------------------------ }

type
  { Property editor to select an animation on TCastleThirdPersonNavigation. }
  TThirdPersonAnimationPropertyEditor = class(TStringPropertyEditor)
  public
    function GetAttributes: TPropertyAttributes; override;
    procedure GetValues(Proc: TGetStrProc); override;
  end;

function TThirdPersonAnimationPropertyEditor.GetAttributes: TPropertyAttributes;
begin
  Result := AnimationNamePropAttributes;
end;

procedure TThirdPersonAnimationPropertyEditor.GetValues(Proc: TGetStrProc);
var
  Nav: TCastleThirdPersonNavigation;
  Scene: TCastleSceneCore;
  S: String;
begin
  Proc('');
  Nav := GetComponent(0) as TCastleThirdPersonNavigation;
  Scene := Nav.Avatar;
  if Scene <> nil then
    for S in Scene.AnimationsList do
      Proc(S);
end;

{ TCastleMoveAttackAnimationPropertyEditor ------------------------------------------ }

type
  { Property editor to select an animation on TCastleMoveAttack.
    Lists animations of the behavior parent, if it is a TCastleSceneCore. }
  TCastleMoveAttackAnimationPropertyEditor = class(TStringPropertyEditor)
  public
    function GetAttributes: TPropertyAttributes; override;
    procedure GetValues(Proc: TGetStrProc); override;
  end;

function TCastleMoveAttackAnimationPropertyEditor.GetAttributes: TPropertyAttributes;
begin
  Result := AnimationNamePropAttributes;
end;

procedure TCastleMoveAttackAnimationPropertyEditor.GetValues(Proc: TGetStrProc);
var
  Behavior: TCastleMoveAttack;
  S: String;
begin
  Proc('');
  Behavior := GetComponent(0) as TCastleMoveAttack;
  if Behavior.Parent is TCastleSceneCore then
    for S in TCastleSceneCore(Behavior.Parent).AnimationsList do
      Proc(S);
end;
