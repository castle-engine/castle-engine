{%MainUnit castlescene.pas}
{
  Copyright 2022-2026 Michalis Kamburelis.

  This file is part of "Castle Game Engine".

  "Castle Game Engine" is free software; see the file COPYING.md,
  included in this distribution, for details about the copyright.

  "Castle Game Engine" is distributed in the hope that it will be useful,
  but WITHOUT ANY WARRANTY; without even the implied warranty of
  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

  ----------------------------------------------------------------------------
}

{ Punctual light: point, spot, directional. }

{$ifdef read_interface}

type
  { Possible techniques to calculate shadows. }
  TShadowsTechnique = (
    { Shadow maps.

      Each light casting shadows this way has an associated shadow map
      texture, which must be updated when the scene changes.
      In typical cases, it is just updated every frame.

      Pay attention to the resolution of the shadow map texture
      in @link(TCastleShadowMap.Size) and other parameters in @link(TCastleShadowMap).
      They need careful configuration to make shadows look best.

      Shadow casters can be arbitrary object (there's no requirement for them
      to be 2-manifold, like in case of shadow volumes).
      They can also use alpha testing, and be animated on GPU.
      In effect, this technique can be more functional and faster than shadow
      volumes, if configured correctly.

      Multiple lights casting shadow maps are supported out-of-the-box.

      See @url(https://castle-engine.io/shadow_maps shadow maps) for more details. }
    stMaps,

    { Shadow volumes.

      Each light casting shadows this way introduces another rendering pass.

      The shadows are only cast by models that are 2-manifold, which means
      that every edge has exactly 2 neighboring faces.
      You can force considering a model to be 2-manifold by
      @link(TCastleRenderOptions.WholeSceneManifold), though artifacts will
      appear if the scene is not really 2-manifold.

      The shadows are precise, sharp.

      Using shadow volumes forces the shadow casters to be animated on CPU,
      which may hurt performance if you use @url(https://castle-engine.io/skin
      skinned animation).

      Right now, we only support a single light source for casting such shadows.
      TODO: Though this limitation will be lifted, see
      https://github.com/castle-engine/castle-engine/pull/740 .
      But still every new light casting shadow volumes will introduce
      new rendering pass -- so it will be prohibitively slow for too many lights.

      See @url(https://castle-engine.io/shadow_volumes shadow volumes)
      for more details. }
    stVolumes
  );

  { Parameters of the shadow map calculation,
    used when @link(TCastlePunctualLight.ShadowsTechnique) is stMaps and
    @link(TCastlePunctualLight.Shadows) are enabled. }
  TCastleShadowMap = class(TCastleComponent)
  strict private
    FSize: Integer;
    FAutomaticUpdate: Boolean;
    FScale: Single;
    FBias: Single;
    FSampling: TShadowSampling;
    procedure SetSize(const Value: Integer);
    procedure SetAutomaticUpdate(const Value: Boolean);
    procedure SetScale(const Value: Single);
    procedure SetBias(const Value: Single);
    procedure SetSampling(const Value: TShadowSampling);
    { Update FNode.Size and FNode.Sampling, recreating the shadow map texture
      (if it was already created), as it depends on them. }
    procedure UpdateNodeRecreateResource;
  private
    FNode: TGeneratedShadowMapNode;
  public
    const
      DefaultSize = TGeneratedShadowMapNode.DefaultSize;
      DefaultScale = TGeneratedShadowMapNode.DefaultScale;
      DefaultBias = TGeneratedShadowMapNode.DefaultBias;
      DefaultAutomaticUpdate = true;
      DefaultSampling = DefaultShadowSampling;

    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    function PropertySections(const PropertyName: String): TPropertySections; override;

    { Update shadow map at the soonest possible moment.
      Use this only when @link(AutomaticUpdate) is @false, ignored otherwise. }
    procedure Update;

  published
    { Resolution (size) of the shadow maps texture.
      Smaller values imply faster updates, but look worse (blurred
      at shadow edges). }
    property Size: Integer read FSize write SetSize default DefaultSize;

    { Should the shadow map be automatically updated,
      which typically means it is rendered every frame.

      (Engine already tries to optimize it under the hood,
      it will not be updated when we are certain that no change occurred.
      But in most practical cases, you have something animating in the game,
      and it will trigger updating shadow maps every frame.)

      Setting this to @false allows to be more optimal, at the risk of possibly
      showing outdated shadows. In such case, you must manually call
      @link(Update) method whenever the shadow map should be updated. }
    property AutomaticUpdate: Boolean
      read FAutomaticUpdate write SetAutomaticUpdate default DefaultAutomaticUpdate;

    { Control the offset (scale for glPolygonOffset) with which the shadow map
      is applied. See @url(https://castle-engine.io/shadow_maps shadow maps)
      for details. }
    property Scale: Single read FScale write SetScale
      {$ifdef FPC}default DefaultScale{$endif};

    { Control the offset (bias for glPolygonOffset) with which the shadow map
      is applied. See @url(https://castle-engine.io/shadow_maps shadow maps)
      for details. }
    property Bias: Single read FBias write SetBias
      {$ifdef FPC}default DefaultBias{$endif};

    { Sampling of the shadow map affects the performance and sharp look of the shadows.
      Special value ssVarianceShadowMaps activates also a different storage
      (variance shadow maps), which sometimes looks better. }
    property Sampling: TShadowSampling read FSampling write SetSampling
      {$ifdef FPC}default DefaultSampling{$endif};
  end;

  { Ancestor class for all punctual lights: point, spot, directional.

    The name "punctual" follows the glTF terminology,
    https://github.com/KhronosGroup/glTF/tree/main/extensions/2.0/Khronos/KHR_lights_punctual .
    Punctual lights are infinitely small points that emit light from simple position
    or direction. This makes them different e.g. from area lights, of environment lights. }
  TCastlePunctualLight = class(TCastleAbstractLight)
  strict private
    FShadows: Boolean;
    FShadowsTechnique: TShadowsTechnique;
    FShadowMap: TCastleShadowMap;
    procedure SetShadows(const Value: Boolean);
    procedure SetShadowsTechnique(const Value: TShadowsTechnique);
    { Update FScene nodes to reflect current state of Shadows* properties. }
    procedure UpdateShadows;
  protected
    FPunctualLight: TAbstractPunctualLightNode; //< Descendants should set it in constructor
  public
    const
      DefaultShadowsTechnique = stVolumes;

    constructor Create(AOwner: TComponent); override;
    procedure AfterConstruction; override;
    function PropertySections(const PropertyName: String): TPropertySections; override;
  published
    { Cast shadows from this light.

      See values of @link(TShadowsTechnique) for the possible ways how
      we can calculate shadows, and their advantages / disadvantages.
      Use @link(ShadowsTechnique) to control the current technique used.

      When shadow maps are uses (if this is @true and
      @link(ShadowsTechnique) is set to @link(stMaps)), @link(ShadowMap)
      allows to customize the shadow map settings. }
    property Shadows: Boolean read FShadows write SetShadows default false;

    { Design note (not in API docs):
      I did consider merging the Shadows boolean with ShadowsTechnique,
      to be an enum with additional value "stNone".
      Rejected:
      Separate Boolean to choose whether shadows are enabled at all,
      separate from choosing shadows technique, seems more natural.
      It is, conceptually, a different decision "do I want shadows" vs
      "what shadows technique do I want" and users may want to toggle one
      without touching the other. }

    { Current technique to calculate shadows, if requested by @link(Shadows).
      See docs of @link(TShadowsTechnique) value for the possible ways
      and their advantages / disadvantages.

      When shadow maps are uses (if @link(Shadows) is @true and
      @link(ShadowsTechnique) is set to @link(stMaps)), @link(ShadowMap)
      allows to customize the shadow map settings. }
    property ShadowsTechnique: TShadowsTechnique
      read FShadowsTechnique write SetShadowsTechnique default DefaultShadowsTechnique;

    { Shadow map settings. }
    property ShadowMap: TCastleShadowMap read FShadowMap;
  end;

{$endif read_interface}

{$ifdef read_implementation}

{ TCastleShadowMap ----------------------------------------------------------- }

constructor TCastleShadowMap.Create(AOwner: TComponent);
begin
  inherited;
  FSize := DefaultSize;
  FAutomaticUpdate := DefaultAutomaticUpdate;
  FScale := DefaultScale;
  FBias := DefaultBias;
  FSampling := DefaultSampling;

  FNode := TGeneratedShadowMapNode.Create;
  FNode.WaitForRelease;

  // synchronize FNode with current property values
  FNode.Size := FSize;
  if FAutomaticUpdate then
    FNode.Update := upAlways
  else
    FNode.Update := upNone;
  FNode.Scale := FScale;
  FNode.Bias := FBias;
  FNode.Sampling := FSampling;
end;

destructor TCastleShadowMap.Destroy;
begin
  NodeRelease(FNode);
  inherited;
end;

function TCastleShadowMap.PropertySections(
  const PropertyName: String): TPropertySections;
begin
  if ArrayContainsString(PropertyName, ['Size', 'AutomaticUpdate',
      'Scale', 'Bias', 'Sampling']) then
    Result := [psBasic]
  else
    Result := inherited PropertySections(PropertyName);
end;

procedure TCastleShadowMap.UpdateNodeRecreateResource;
var
  RecreateResource: Boolean;
begin
  { TODO: Doing the explicit TTextureResources.Unprepare/Prepare should
    not be necessary. Merely changing FNode properties should be enough. }
  RecreateResource :=
    (FNode.InternalRendererResource <> nil) and
    (FNode.Scene <> nil);
  if RecreateResource then
    TTextureResources.Unprepare(FNode);

  FNode.Size := FSize;
  FNode.Sampling := FSampling;

  if RecreateResource then
  begin
    TTextureResources.Prepare((FNode.Scene as TCastleScene).RenderOptions, FNode);
    // new texture has undefined contents, so make sure to render to it
    FNode.GenTexFunctionality.InternalUpdateNeeded := true;
    Update;
  end;
end;

procedure TCastleShadowMap.SetSize(const Value: Integer);
begin
  if FSize <> Value then
  begin
    FSize := Value;
    UpdateNodeRecreateResource;
  end;
end;

procedure TCastleShadowMap.SetAutomaticUpdate(const Value: Boolean);
begin
  if FAutomaticUpdate <> Value then
  begin
    FAutomaticUpdate := Value;
    if FAutomaticUpdate then
      FNode.Update := upAlways
    else
      FNode.Update := upNone;
  end;
end;

procedure TCastleShadowMap.SetScale(const Value: Single);
begin
  if FScale <> Value then
  begin
    FScale := Value;
    FNode.Scale := FScale;
  end;
end;

procedure TCastleShadowMap.SetBias(const Value: Single);
begin
  if FBias <> Value then
  begin
    FBias := Value;
    FNode.Bias := FBias;
  end;
end;

procedure TCastleShadowMap.Update;
begin
  if FAutomaticUpdate then
    Exit;
  { upNextFrameOnly will trigger an update, and will change to upNone afterwards
    (see TGeneratedTextureFunctionality.PostUpdate) }
  FNode.Update := upNextFrameOnly;
end;

procedure TCastleShadowMap.SetSampling(const Value: TShadowSampling);
begin
  if FSampling <> Value then
  begin
    FSampling := Value;
    { Recreate the resource, because variance shadow maps
      need a different texture format than other sampling methods. }
    UpdateNodeRecreateResource;
  end;
end;

{ TCastlePunctualLight ------------------------------------------------------- }

constructor TCastlePunctualLight.Create(AOwner: TComponent);
begin
  inherited;
  FShadowsTechnique := DefaultShadowsTechnique;

  FShadowMap := TCastleShadowMap.Create(Self);
  FShadowMap.SetSubComponent(true);
  FShadowMap.Name := 'ShadowMap';
end;

procedure TCastlePunctualLight.AfterConstruction;
begin
  inherited;
  { Always set DefaultShadowMap, as it doesn't cause shadows by itself
    (it is only taken into account when FPunctualLight.Shadows=true).
    TODO: We do this now in UpdateShadows. }
  //FPunctualLight.DefaultShadowMap := FShadowMap.FNode;
end;

procedure TCastlePunctualLight.SetShadows(const Value: Boolean);
begin
  if FShadows <> Value then
  begin
    FShadows := Value;
    UpdateShadows;
  end;
end;

procedure TCastlePunctualLight.SetShadowsTechnique(const Value: TShadowsTechnique);
begin
  if FShadowsTechnique <> Value then
  begin
    FShadowsTechnique := Value;
    UpdateShadows;
  end;
end;

procedure TCastlePunctualLight.UpdateShadows;
var
  ShadowVolumes, ShadowMaps: Boolean;
begin
  ShadowVolumes := Shadows and (FShadowsTechnique = stVolumes);
  ShadowMaps := Shadows and (FShadowsTechnique = stMaps)
    // TODO: completely disable activating shadow maps on point lights, otherwise causes weird errors
    and (not (Self is TCastlePointLight));

  { These changes are light-weight: only chLightForShadowVolumes, which merely
    invalidates scene's fvMainLightForShadows. }
  FPunctualLight.ShadowVolumesMain := ShadowVolumes;
  FPunctualLight.ShadowVolumes := ShadowVolumes;

  { TODO: It would be better to not need this switching, and just set
    FdDefaultShadowMap in TCastlePunctualLight.AfterConstruction,
    but for now it causes a flood of warnings about uninitialized shadow maps. }
  if ShadowMaps then
    FPunctualLight.FdDefaultShadowMap.Value := FShadowMap.FNode
  else
    FPunctualLight.FdDefaultShadowMap.Value := nil;

  { This change is heavy-weight: it will cause Scene.ChangedAll. }
  FPunctualLight.Shadows := ShadowMaps;
end;

function TCastlePunctualLight.PropertySections(const PropertyName: String): TPropertySections;
begin
  if ArrayContainsString(PropertyName, ['Shadows', 'ShadowsTechnique',
      'ShadowMap']) then
    Result := [psBasic]
  else
    Result := inherited PropertySections(PropertyName);
end;

{$endif read_implementation}
