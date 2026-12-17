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

{ Shadow maps internal utilities. }
unit CastleInternalShadowMaps;

{$I castleconf.inc}

interface

uses X3DNodes, CastleShapes;

{ Initialize shadow maps for nodes (TX3DNode) with a shape tree (TShapeTree).

  This:

  - initializes TShape.InternalShadowMaps on all shapes.

  - calls EnumerateShadowMaps for every shadow map used.

  How it works:

  - Every shape that receives shadows (using shadow maps)
    will have TShape.InternalShadowMaps assigned to a list of
    TGeneratedShadowMapNode nodes that are used to receive shadows.

  - This follows information from
    TAppearanceNode.FdReceiveShadows and
    TAbstractPunctualLightNode.Shadows.

  - Also, each TGeneratedShadowMapNode.Light will be correct, regardless
    of the initial value in X3D file.
    It will be the light source that casts shadows on this shape using
    this shadow map.

  - Also, each DefaultShadowMap is set, for lights casting shadows by shadow maps.

  Also, this auto-calculates projection fields on light nodes
  with TAbstractPunctualLightNode.Shadows = true.

  @param(EnumerateShadowMaps Function to call for every TGeneratedShadowMapNode
    that is used. Only when Enable.)
}
procedure ProcessShadowMapsReceivers(
  const Model: TX3DNode; const Shapes: TShapeTree;
  const Enable: boolean;
  const EnumerateShadowMaps: TEnumerateShapeTexturesFunction);

implementation

uses SysUtils, Generics.Collections,
  CastleUtils, CastleStringUtils, CastleImages,
  CastleBoxes, CastleLog, CastleVectors, CastleRectangles;

type
  { Information about light source relevant for shadow maps. }
  TLight = record
    { Light casting shadow maps. }
    Light: TAbstractPunctualLightNode;
    { Shadow map node.
      Always Light.DefaultShadowMap is assigned to this.
      Always ShadowMap.Light is assigned to @link(Light).
      So these are inter-linked. }
    ShadowMap: TGeneratedShadowMapNode;
    ShadowReceiversBox: TBox3D;
  end;
  PLight = ^TLight;

  TLightList = class({$ifdef FPC}specialize{$endif} TStructList<TLight>)
  public
    ShadowCastersBox: TBox3D;
    LightsCastingOnEverything: TX3DNodeList;

    { Should we enable shadow maps during ShapeProcess. }
    EnableShadowMaps: Boolean;

    { Find existing or add new TLight record for this light node.
      This also creates shadow map for this light. }
    function FindLight(const Light: TAbstractPunctualLightNode): PLight;

    procedure ShapeProcess(const Shape: TShape);

    { Finish calculating light's projectionXxx parameters,
      and assign them to the light node. }
    procedure HandleLightAutomaticProjection(const Light: TLight);

    { Add light node to LightsCastingOnEverything, if shadows=TRUE. }
    procedure HandleLightCastingOnEverything(Node: TX3DNode);
  end;

function TLightList.FindLight(const Light: TAbstractPunctualLightNode): PLight;
var
  I: Integer;
begin
  for I := 0 to Count - 1 do
    if L[I].Light = Light then
      Exit(PLight(Ptr(I)));

  { add a new TLight record }
  Result := PLight(Add);
  Result^.Light := Light;
  Result^.ShadowReceiversBox := TBox3D.Empty;

  { create or use existing TGeneratedShadowMapNode }
  Result^.ShadowMap := Light.DefaultShadowMap;
  if Result^.ShadowMap = nil then
  begin
    Result^.ShadowMap := TGeneratedShadowMapNode.Create;
    { Allows castle-model-viewer lights editor to easily configure this node.
      Logic of CastleRendererInternalLights also assumes that lights have
      Light.DefaultShadowMap assigned. }
    Light.DefaultShadowMap := Result^.ShadowMap;
    Result^.ShadowMap.Update := upAlways;
  end;

  { Regardless if ShadowMap is taken from Light.DefaultShadowMap or created,
    always set "light" to our light. This way user doesn't have to
    specify that defaultShadowMap.light is the same light as parent. }
  Result^.ShadowMap.Light := Light;
end;

procedure TLightList.ShapeProcess(const Shape: TShape);

  { Add given light to Shape. }
  procedure HandleLight(LightNode: TAbstractPunctualLightNode);
  var
    Light: PLight;
  begin
    // create Shape.InternalShadowMaps if necessary
    if Shape.InternalShadowMaps = nil then
      Shape.InternalShadowMaps := TGeneratedShadowMapNodeList.Create(false);

    // add Light^.ShadowMap to Shape.InternalShadowMaps
    Light := FindLight(LightNode);
    if Shape.InternalShadowMaps.IndexOf(Light^.ShadowMap) = -1 then
      Shape.InternalShadowMaps.Add(Light^.ShadowMap);

    Light^.ShadowReceiversBox.Include(Shape.BoundingBox);
  end;

  { Account for the fact Shape casts shadows. }
  procedure HandleShadowCaster;
  begin
    ShadowCastersBox.Include(Shape.BoundingBox);
  end;

var
  I: Integer;
  App: TAppearanceNode;
begin
  { Clear InternalShadowMaps, it will be refilled if EnableShadowMaps.
    Do not free it, to avoid wasting time in typical case when HandleLight
    would need recreate it. }
  if Shape.InternalShadowMaps <> nil then
    Shape.InternalShadowMaps.Clear;

  if EnableShadowMaps then
  begin
    { Handle VRML 1.0 nodes, without TShapeNode, early.
      They cannot be shadow maps receivers, but they can be shadow casters. }
    if Shape.Node = nil then
    begin
      HandleShadowCaster;
      Exit; { VRML <= 1.0 shapes  }
    end;

    App := Shape.Node.Appearance;
    if (App = nil) or App.ShadowCaster then
      HandleShadowCaster;

    // handle Appearance.receiveShadows
    if App <> nil then
    begin
      for I := 0 to App.FdReceiveShadows.Count - 1 do
        if App.FdReceiveShadows[I] is TAbstractPunctualLightNode then
          HandleLight(TAbstractPunctualLightNode(App.FdReceiveShadows[I]));
    end;

    // add receiving shadows implied by shadows=TRUE on light sources
    for I := 0 to LightsCastingOnEverything.Count - 1 do
      HandleLight(TAbstractPunctualLightNode(LightsCastingOnEverything[I]));
  end;
end;

const
  { TODO: These should be configurable at shadow map.
    Right now, our auto-calculation follows box within the current scene,
    which is useless because we have cross-scene lights,
    and most lights (ones in TCastleAbstractLight) are alone in their scene. }
  DefaultProjectionNear = 0.1;
  DefaultProjectionFar = 100;

procedure TLightList.HandleLightAutomaticProjection(const Light: TLight);

  { Auto-calculate projection near and far, knowing that light's
    projection location and direction are set now. }
  procedure AutoCalculateProjectionNearFar;
  var
    ProjectionNear, ProjectionFar: Single;
    MinReceiverDistance, MaxReceiverDistance: Single;
  begin
    if ShadowCastersBox.IsEmpty then
    begin
      { No shadow casters in this scene (but maybe shadow casters in other scenes). }
      ProjectionNear := DefaultProjectionNear;
      ProjectionFar := DefaultProjectionFar;
    end else
    begin
      { Projection near/far must include all shadow casters between
        light source and the shadow receivers. }
      Light.Light.Box3DDistances(ShadowCastersBox, ProjectionNear, ProjectionFar);
      Light.Light.Box3DDistances(Light.ShadowReceiversBox, MinReceiverDistance, MaxReceiverDistance);
      // MinReceiverDistance is ignored

      MaxVar(ProjectionNear, 0);
      MinVar(ProjectionFar, MaxReceiverDistance);

      if ProjectionNear > ProjectionFar then
      begin
        { No shadow casters that can cast shadows on our shadow receivers?
          (but maybe shadow casters in other scenes). }
        ProjectionNear := DefaultProjectionNear;
        ProjectionFar := DefaultProjectionFar;
      end else
      begin
        { So we know now that ProjectionNear >= 0 and
          ProjectionFar >= ProjectionNear. }

        { final correction of auto-calculated projectionFar: must be > 0 }
        if ProjectionFar <= 0 then
          ProjectionFar := 1;

        { Make ProjectionFar larger and ProjectionNear smaller, since
          1. At the beginning of the projection range
             the depth texture has the best precision.
          2. The range should be slightly larger than ShadowCastersBox anyway,
             to be sure to capture shadow casters exactly at the begin/end
             of projection range (like a box side exactly at the beginning
             of ShadowCastersBox range in demo_models/shadow_spot_simple.wrl). }
        ProjectionFar := ProjectionFar * 2.0;
        ProjectionNear := ProjectionNear / 2.0;

        { final correction of auto-calculated projectionNear: must be > 0,
          and preferably > some epsilon of projectionFar (to avoid depth
          precision problems). }
        MaxVar(ProjectionNear, ProjectionFar * 0.001);
      end;
    end;

    WritelnLog('Shadow Maps', Format('Auto-calculated light source "%s" projectionNear is %f, projectionFar is %f',
      [Light.Light.NiceName, ProjectionNear, ProjectionFar]));

    { Set light node's projectionXxx values, if they are needed. }
    if Light.Light.FdProjectionNear.Value = 0 then
      Light.Light.FdProjectionNear.Value := ProjectionNear;
    if Light.Light.FdProjectionFar.Value = 0 then
      Light.Light.FdProjectionFar.Value := ProjectionFar;
  end;

  procedure AutoCalculateProjectionForDirectionalLight(
    const LightNode: TDirectionalLightNode);
  var
    Pos, Dir, Side, Up, MinCorner, MaxCorner: TVector3;
    ProjectionLocation: TVector3;
    ProjectionRectangle: TFloatRectangle;
  begin
    if LightNode.FdProjectionRectangle.Value.IsPerfectlyZero and
      (not ShadowCastersBox.IsEmpty) then
    begin
      LightNode.GetView(Pos, Dir, Side, Up);
      MinCorner := ShadowCastersBox.MinimumCorner(LightNode.ProjectionWorldDirection);
      MaxCorner := ShadowCastersBox.MaximumCorner(LightNode.ProjectionWorldDirection);
      { do not place ProjectionLocation exactly at MinCorner, it would be too close
        to ShadowCastersBox, forcing projectionNear always almost zero. }
      ProjectionLocation :=
        //MinCorner - (MaxCorner - MinCorner)
        MinCorner * 2 - MaxCorner; // same thing
      ProjectionRectangle := ShadowCastersBox.OrthoProject(
        ProjectionLocation, Dir, Side, Up);
      LightNode.FdProjectionRectangle.Value := ProjectionRectangle.ToX3DVector;
      LightNode.FdProjectionLocation.Value :=
        LightNode.InverseTransform.MultPoint(ProjectionLocation);

      WritelnLog('Shadow Maps', Format('Auto-calculated directional light source "%s" projectionLocation as %s, projectionRectangle as %s',
        [Light.Light.NiceName,
         ProjectionLocation.ToString,
         ProjectionRectangle.ToString]));
    end;
  end;

begin
  { calculate projectionLocation/Rectangle first,
    since projectionLocation determines the right range for projectionNear/Far }
  if Light.Light is TDirectionalLightNode then
    AutoCalculateProjectionForDirectionalLight(
      TDirectionalLightNode(Light.Light));
  AutoCalculateProjectionNearFar;
end;

procedure TLightList.HandleLightCastingOnEverything(Node: TX3DNode);
begin
  if TAbstractPunctualLightNode(Node).Shadows then
    LightsCastingOnEverything.Add(Node);
end;

procedure ProcessShadowMapsReceivers(
  const Model: TX3DNode; const Shapes: TShapeTree;
  const Enable: boolean;
  const EnumerateShadowMaps: TEnumerateShapeTexturesFunction);
var
  Lights: TLightList;
  L: PLight;
  I: Integer;
begin
  { This is valid situation (TCastleSceneCore.RootNode may be nil).
    Nothing to do then. }
  if Model = nil then Exit;

  Lights := TLightList.Create;
  try
    Lights.EnableShadowMaps := Enable;
    Lights.ShadowCastersBox := TBox3D.Empty;

    { calculate Lights.LightsCastingOnEverything first }
    Lights.LightsCastingOnEverything := TX3DNodeList.Create(false);
    Model.EnumerateNodes(TAbstractPunctualLightNode,
      {$ifdef FPC}@{$endif}Lights.HandleLightCastingOnEverything,
      false);

    { Shapes.Traverse here enumerate all (active and not) shapes.
      In case a shape is not active, it may become active later
      (e.g. by Switch.whichChoice change), and ProcessShadowMapsReceivers
      will not necessarily be run again. So we better account for this
      shape already. }
    Shapes.Traverse({$ifdef FPC}@{$endif} Lights.ShapeProcess, false);

    { Add to Lights all lights from LightsCastingOnEverything.
      Otherwise lights that are in LightsCastingOnEverything,
      but are not present in any shape (which is possible if we have no shapes,
      like in TCastleAbstactPunctualLight) would not be present in Lights,
      and thus would not be send to EnumerateShadowMaps. }
    for I := 0 to Lights.LightsCastingOnEverything.Count - 1 do
      Lights.FindLight(TAbstractPunctualLightNode(Lights.LightsCastingOnEverything[I]));

    { calculate projection parameters for all lights
      and call EnumerateShadowMaps }
    for I := 0 to Lights.Count - 1 do
    begin
      L := PLight(Lights.Ptr(I));
      Lights.HandleLightAutomaticProjection(L^);
      Assert(L^.ShadowMap <> nil);
      EnumerateShadowMaps(nil, L^.ShadowMap);
    end;

    FreeAndNil(Lights.LightsCastingOnEverything);
  finally FreeAndNil(Lights) end;
end;

end.
