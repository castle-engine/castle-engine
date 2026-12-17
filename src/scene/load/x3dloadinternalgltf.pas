{
  Copyright 2018-2026 Michalis Kamburelis.

  This file is part of "Castle Game Engine".

  "Castle Game Engine" is free software; see the file COPYING.md,
  included in this distribution, for details about the copyright.

  "Castle Game Engine" is distributed in the hope that it will be useful,
  but WITHOUT ANY WARRANTY; without even the implied warranty of
  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

  ----------------------------------------------------------------------------
}

{ Load and save models in the glTF 2.0 format, converting to/from X3D nodes graph.
  Routines in this unit are internally used by the @link(LoadNode) to load
  a glTF file, and by @link(SaveNode) to save a glTF file. }
unit X3DLoadInternalGltf;

{$I castleconf.inc}

interface

implementation

uses
  // standard units
  Classes,SysUtils, TypInfo, Math, Generics.Collections,
  // PasGLTF units
  CastlePasGLTF, CastlePasJSON,
  // CGE units
  CastleUtils, CastleVectors, X3DNodes, X3DLoad, X3DFields,
  CastleClassUtils, CastleDownload, CastleUriUtils, CastleLog,
  CastleStringUtils, CastleTextureImages, CastleQuaternions,
  CastleImages, CastleVideos, CastleTimeUtils, CastleTransform,
  CastleLoadGltf, X3DLoadInternalUtils, CastleBoxes, CastleColors,
  CastleRenderOptions;

{ This unit implements reading glTF into X3D.
  We're using PasGLTF from Bero: https://github.com/BeRo1985/pasgltf/

  Docs:

  - To understand glTF, and PasGLTF API, see the glTF specification:
    https://github.com/KhronosGroup/glTF/tree/master/specification/2.0

  - This unit converts glTF to an X3D scene graph,
    so you should be familiar with X3D as well:
    https://castle-engine.io/vrml_x3d.php .

  - See https://castle-engine.io/creating_data_model_formats.php .

  TODOs:

  - In the future, we would like to avoid using
    Accessor.DecodeAsXxx. Instead we should load binary data straight to GPU,
    looking at buffers, already exposed by PasGLTF.
    New X3D node, like BufferGeometry (same as X3DOM) will need to be
    invented for this, and CastleInternalGeometryArrays will need to be rearranged.

  - Morph targets, or their animations, are not supported yet.

  - Skin animation is done by calculating CoordinateInterpolator at loading.
    At runtime we merely animate using CoordinateInterpolator.
    While this is simple, it has disadvantages:

    - Loading time is longer, as we need to calculate CoordinateInterpolator.
    - At runtime, interpolation and animation blending can only interpolate
      sets of positions (not bones) so:
      - They are not as accurate,
      - CoordinateInterpolator interpolation is done on CPU,
        it processes all mesh positions each frame.
        This is unoptimal, as glTF skinning can be done on GPU, with much smaller runtime cost.

  - See https://castle-engine.io/roadmap .
}

{ Convert simple types ------------------------------------------------------- }

function Vector3FromGltf(const V: TPasGLTF.TVector3): TVector3;
begin
  // as it happens, both structures have the same memory layout, so copy by a fast Move
  Assert(SizeOf(V) = SizeOf(Result));
  Move(V, Result, SizeOf(Result));
end;

function Vector4FromGltf(const V: TPasGLTF.TVector4): TVector4;
begin
  // as it happens, both structures have the same memory layout, so copy by a fast Move
  Assert(SizeOf(V) = SizeOf(Result));
  Move(V, Result, SizeOf(Result));
end;

function Matrix4FromGltf(const M: TPasGLTF.TMatrix4x4): TMatrix4;
begin
  // as it happens, both structures have the same memory layout, so copy by a fast Move
  Assert(SizeOf(M) = SizeOf(Result));
  Move(M, Result, SizeOf(Result));
end;

{ Convert glTF rotation (quaternion) to X3D (axis-angle). }
function RotationFromGltf(const V: TPasGLTF.TVector4): TVector4;
var
  RotationQuaternion: TQuaternion;
begin
  RotationQuaternion.Data.Vector4 := Vector4FromGltf(V);
  Result := RotationQuaternion.ToAxisAngle;
end;

{ TMyGltfDocument ------------------------------------------------------------ }

type
  { Descendant of TPasGLTF.TDocument that changes URI loading,
    to load URI using our CastleDownload, thus supporting all our URLs. }
  TMyGltfDocument = class(TPasGLTF.TDocument)
  strict private
    function CastleGetUri(const aUri: TPasGLTFUTF8String): TStream;
  public
    constructor Create(const Stream: TStream; const BaseUrl: String); reintroduce;
  end;

constructor TMyGltfDocument.Create(const Stream: TStream; const BaseUrl: String);
begin
  inherited Create;

  { The interpretation of RootPath lies on our side, in GetUri implementation.
    Just use it to store BaseUrl then. }
  RootPath := BaseUrl;
  GetUri := {$ifdef FPC}@{$endif}CastleGetUri;

  LoadFromStream(Stream);
end;

function TMyGltfDocument.CastleGetUri(const aUri: TPasGLTFUTF8String): TStream;
begin
  { Resolve and open URI using our CGE functions.
    Without this, TPasGLTF.TDocument.DefaultGetUri would always use TFileStream.Create,
    and not work e.g. with Android assets. }
  Result := Download(CombineUri(RootPath, aUri));
end;

{ TGltfAppearanceNode -------------------------------------------------------- }

type
  { X3D Appearance node extended to carry some additional information specified
    in glTF materials. }
  TGltfAppearanceNode = class(TAppearanceNode)
  public
    DoubleSided: Boolean;
    { Some glTF geometry is using this.
      Deliberately defined such that default @false is OK,
      and during import it may be set to @true. }
    Used: Boolean;
    { Some glTF geometry that is possibly lit is using this.
      All geometries are "lit" except lines and points without normals,
      see https://registry.khronos.org/glTF/specs/2.0/glTF-2.0.html#point-and-line-materials .
      Deliberately defined such that default @false is OK,
      and during import it may be set to @true. }
    UsedAsLit: Boolean;
  end;

{ TSkinToInitialize ---------------------------------------------------------- }

type
  TSkinToInitializeList = class;

  { Information about skin, to be used later. }
  TSkinToInitialize = class
  strict private
    FCanonical: TSkinToInitialize;
  public
    { The glTF skin this information is about. }
    GltfSkin: TPasGLTF.TSkin;

    { Decoded inverse bind matrices. }
    InverseBindMatrices: TPasGLTF.TMatrix4x4DynamicArray;

    { Each item here is a TAbstractGroupingNode.
      Direct children of each of TAbstractGroupingNode (grouping node) here
      (that are TShapeNode and have SkinWeights0 and SkinJoints0 fields)
      should have skinning applied. }
    ParentsOfShapes: TX3DNodeList;

    { Instead of adding shapes to this skin, add them to the "canonical" skin
      indicated by this property.
      This is either @nil, or something other than Self.

      We set skin as canonical when we find another skin that is "equivalent" to it,
      meaning it has the same skeleton, joints, and inverse bind matrices.

      Such skins can be safely merged into a single X3D TSkinNode, gathering shapes
      into one TSkinNode.FdShapes list.

      This allows to support glTF files that declare multiple, but identical, skins.
      And some shapes using one skin, some the other.
      While we don't support in general multiple skins using same skeleton
      (we warn about it), but in this case this can be supported by merging skins,
      i.e. have one skin with all shapes.

      Testcase: Kenney "mini characters" exported by UnityGLTF, see
      https://forum.castle-engine.io/t/cge-doesnt-load-process-some-glb-models/2158
      There, the body and head meshes reference two distinct skins that have
      identical joints and inverse bind matrices. }
    property Canonical: TSkinToInitialize read FCanonical;

    constructor Create;
    destructor Destroy; override;

    { Initialize @link(InverseBindMatrices) by decoding the accessor
      specified in GltfSkin.InverseBindMatrices. }
    procedure InitializeInverseBindMatrices(const Document: TPasGLTF.TDocument);

    { Find Canonical value by looking for equivalent skins on
      the SkinsToInitialize list.
      Call this *before* adding this TSkinToInitialize to SkinsToInitialize
      but after setting GltfSkin and InverseBindMatrices. }
    procedure InitializeCanonical(const SkinsToInitialize: TSkinToInitializeList);

    { Fill count and contents of Target from our InverseBindMatrices.
      Since we read the InverseBindMatrices anyway,
      for InitializeCanonical, so we can later use them many times. }
    procedure AssignToInverseBindMatrices(const Target: TMatrix4List);
  end;

  TSkinToInitializeList = class({$ifdef FPC}specialize{$endif}
    TObjectDictionary<TPasGLTF.TSkin, TSkinToInitialize>)
  end;

constructor TSkinToInitialize.Create;
begin
  inherited;
  ParentsOfShapes := TX3DNodeList.Create(false);
end;

destructor TSkinToInitialize.Destroy;
begin
  FreeAndNil(ParentsOfShapes);
  inherited;
end;

procedure TSkinToInitialize.InitializeInverseBindMatrices(const Document: TPasGLTF.TDocument);
var
  Accessor: TPasGLTF.TAccessor;
begin
  if (not Between(GltfSkin.InverseBindMatrices, 0, Document.Accessors.Count - 1)) then
  begin
    WritelnWarning('glTF', 'Missing glTF accessor (index %d, but we only have %d accessors)', [
      GltfSkin.InverseBindMatrices,
      Document.Accessors.Count
    ]);
    Exit;
  end;
  Accessor := Document.Accessors[GltfSkin.InverseBindMatrices];
  InverseBindMatrices := Accessor.DecodeAsMatrix4x4Array(false);
end;

procedure TSkinToInitialize.InitializeCanonical(
  const SkinsToInitialize: TSkinToInitializeList);

  { Check are two glTF skins "equivalent", which means they have the same
    skeleton root, the same joints (same indexes, in the same order)
    and the same inverse bind matrices. }
  function SkinsEquivalent(const ASkinToInitialize, BSkinToInitialize: TSkinToInitialize): Boolean;
  var
    A, B: TPasGLTF.TSkin;
    I: Integer;
  begin
    A := ASkinToInitialize.GltfSkin;
    B := BSkinToInitialize.GltfSkin;
    if A = B then
      Exit(true);

    if A.Skeleton <> B.Skeleton then
      Exit(false);

    // compare joints
    if A.Joints.Count <> B.Joints.Count then
      Exit(false);
    for I := 0 to A.Joints.Count - 1 do
      if A.Joints[I] <> B.Joints[I] then
        Exit(false);

    Result := (A.InverseBindMatrices = B.InverseBindMatrices) or
      ( ( Length(ASkinToInitialize.InverseBindMatrices) =
          Length(BSkinToInitialize.InverseBindMatrices) ) and
        CompareMem(
          Pointer(ASkinToInitialize.InverseBindMatrices),
          Pointer(BSkinToInitialize.InverseBindMatrices),
          Length(ASkinToInitialize.InverseBindMatrices) * SizeOf(TPasGLTF.TMatrix4x4) )
      );
  end;

var
  SkinToInitialize: TSkinToInitialize;
begin
  Assert(GltfSkin <> nil);
  for SkinToInitialize in SkinsToInitialize.Values do
  begin
    Assert(SkinToInitialize <> Self);
    if SkinsEquivalent(SkinToInitialize, Self) then
    begin
      FCanonical := SkinToInitialize;
      // too verbose for normal usage
      // WritelnLog('Found equivalent skin "%s" for skin "%s", merging shapes into one skin', [
      //   SkinToInitialize.GltfSkin.Name,
      //   GltfSkin.Name
      // ]);
      Exit;
    end;
  end;
end;

procedure TSkinToInitialize.AssignToInverseBindMatrices(const Target: TMatrix4List);
begin
  Target.Count := Length(InverseBindMatrices);
  if Target.Count <> 0 then
    Move(InverseBindMatrices[0], Target.L[0], SizeOf(TMatrix4) * Target.Count);
end;

{ TAnimation ----------------------------------------------------------------- }

type
  // Which TTransformNode field is animated
  TGltfSamplerPath = (
    gsTranslation,
    gsRotation,
    gsScale
  );

  TInterpolator = record
    Node: TAbstractInterpolatorNode;
    Target: TTransformNode;
    Path: TGltfSamplerPath;
  end;

  TInterpolatorList = {$ifdef FPC}specialize{$endif} TList<TInterpolator>;

  { Information about created animation. }
  TAnimation = class
    TimeSensor: TTimeSensorNode;
    Interpolators: TInterpolatorList; //< Only TTransformNode instances
    constructor Create;
    destructor Destroy; override;
  end;

  TAnimationList = {$ifdef FPC}specialize{$endif} TObjectList<TAnimation>;

constructor TAnimation.Create;
begin
  inherited;
  Interpolators := TInterpolatorList.Create;
end;

destructor TAnimation.Destroy;
begin
  FreeAndNil(Interpolators);
  inherited;
end;

{$I x3dloadinternalgltf_skin_bounding_box.inc}

{ TTexture ------------------------------------------------------------------- }

type
  { Texture from glTF information.
    Simpler to initialize than TPasGLTF.TMaterial.TTexture.
    ( https://github.com/BeRo1985/pasgltf/blob/master/src/viewer/UnitGLTFOpenGL.pas
    also does it like this, with TTexture record to handle PBRSpecularGlossiness. ) }
  TTexture = record
    Index: TPasGLTFSizeInt;
    TexCoord: TPasGLTFSizeInt;
    TextureTransform: TPasJSONItem;
    procedure Init;
    function Empty: Boolean;
  end;

procedure TTexture.Init;
begin
  Index := -1;
  TexCoord := 0;
  TextureTransform := nil;
end;

function TTexture.Empty: Boolean;
begin
  Result := Index < 0;
end;

{ TPbrMetallicRoughness ------------------------------------------------------ }

type
  TPbrMetallicRoughness = record
    BaseColorFactor: TVector4;
    BaseColorTexture: TTexture;
    MetallicFactor, RoughnessFactor: Single;
    MetallicRoughnessTexture: TTexture;
    { Read glTF material parameters into PBR metallic-roughness model.

      This internally handles PBR specular-glossiness model, converting
      it into metallic-roughness. See
      https://github.com/KhronosGroup/glTF/tree/master/extensions/2.0/Khronos/KHR_materials_pbrSpecularGlossiness
      https://github.com/KhronosGroup/glTF/blob/master/extensions/2.0/Khronos/KHR_materials_pbrSpecularGlossiness/examples/convert-between-workflows/js/three.pbrUtilities.js
    }
    procedure Read(const Material: TPasGLTF.TMaterial);
  end;

procedure TPbrMetallicRoughness.Read(const Material: TPasGLTF.TMaterial);
const
  { Dielectric specular is RGB color with (0.04,0.04,0.04) defined by glTF spec. }
  DielectricSpecular = 0.04;

  { Equations to convert from specular-glossiness to metallic-roughness from
    https://github.com/KhronosGroup/glTF/tree/master/extensions/2.0/Khronos/KHR_materials_pbrSpecularGlossiness/examples/convert-between-workflows/js
  }

  function SolveMetallic(const Diffuse, Specular, OneMinusSpecularStrength: Single): Single;
  var
    A, B, C, D: Single;
  begin
    if Specular < DielectricSpecular then
      Exit(0);

    A := DielectricSpecular;
    B := Diffuse * OneMinusSpecularStrength / (1 - DielectricSpecular) + Specular - 2 * DielectricSpecular;
    C := DielectricSpecular - Specular;
    D := Max(B * B - 4 * A * C, 0);
    Result := Clamped((-B + Sqrt(D)) / (2 * A), 0, 1);
  end;

  function GetPerceivedBrightness(const C: TCastleColorRGB): Single;
  begin
    Result := Sqrt(0.299 * Sqr(C.X) + 0.587 * Sqr(C.Y) + 0.114 * Sqr(C.Z));
  end;

  procedure ConvertSpecularGlossinessToMetallicRoughness(
    const Diffuse: TVector4; const Specular: TVector3;
    const Glossiness: Single; const HasSpecularGlossinessTexture: Boolean);
  var
    Diffuse3: TVector3;
    OneMinusSpecularStrength: Single;
    BaseColorFromDiffuse, BaseColorFromSpecular: TVector3;
  begin
    OneMinusSpecularStrength := 1 - Specular.Max;
    Diffuse3 := Diffuse.XYZ;
    MetallicFactor := SolveMetallic(GetPerceivedBrightness(Diffuse3), GetPerceivedBrightness(Specular),
      OneMinusSpecularStrength);
    BaseColorFromDiffuse := Diffuse3 * (OneMinusSpecularStrength / (1 - DielectricSpecular) / Max(1 - MetallicFactor, SingleEpsilon));
    BaseColorFromSpecular := (Specular -
      (Vector3(DielectricSpecular, DielectricSpecular, DielectricSpecular) * (1 - MetallicFactor))) *
      (1 / Max(MetallicFactor, SingleEpsilon));
    BaseColorFactor := Vector4(
      TVector3.Lerp(Sqr(MetallicFactor), BaseColorFromDiffuse, BaseColorFromSpecular),
      Diffuse.W { BaseColor.alpha is just copied from Diffuse.alpha }
    );
    RoughnessFactor := 1 - Glossiness;

    if HasSpecularGlossinessTexture then
    begin
      { This whole conversion isn't really correct if material has SpecularGlossinessTexture,
        since this changes specular/glossiness per-pixel,
        and we cannot account for that without shader.

        In particular glossiness may be left as 1 (default),
        causing roughness 0, which results in black material,
        for Bee from https://github.com/castle-engine/castle-model-viewer/issues/27 .

        For now just avoid having RoughnessFactor ridiculously low. }
      RoughnessFactor := Max(RoughnessFactor, 0.5);
    end;

    (*
    Writeln('PBR specular-glossiness to metallic-roughness:' + NL +
      '  Input Diffuse ' + Diffuse.ToString + NL +
      '  Input Specular ' + Specular.ToString + NL +
      '  Input Glossiness ', Glossiness:1:2, NL +
      '  ->' + NL +
      '  Output Base ' + BaseColorFactor.ToString + NL +
      '  Output Metallic ', MetallicFactor:1:2, NL +
      '  Output Roughness ', RoughnessFactor:1:2
    ); *)
  end;

  procedure ReadSpecularGlossiness(const JsonSpecGloss: TPasJSONItemObject);
  var
    JSONItem, Exts: TPasJSONItem;
    DiffuseFactor: TVector4;
    SpecularFactor: TVector3;
    GlossinessFactor: Single;
    DiffuseTexture, SpecularGlossinessTexture: TTexture;
    DiffuseJson, SpecularGlossinessJson: TPasJSONItemObject;
  begin
    { Read PBR specular-glossiness subset.
      As we only read subset, we use it only when
      Material.PBRMetallicRoughness is empty, despite
      https://github.com/KhronosGroup/glTF/tree/main/extensions/2.0/Archived/KHR_materials_pbrSpecularGlossiness
      advising to use specular-glossiness if you can.

      Code below, to read specular-glossiness from JSON, is based on PasGLTF UnitGLTFOpenGL. }

    DiffuseFactor := Vector4(1, 1, 1, 1); // default
    JSONItem := JsonSpecGloss.Properties['diffuseFactor'];
    if Assigned(JSONItem) and
       (JSONItem is TPasJSONItemArray) and
       (TPasJSONItemArray(JSONItem).Count = 4) then
    begin
      DiffuseFactor.X := TPasJSON.GetNumber(TPasJSONItemArray(JSONItem).Items[0], 1);
      DiffuseFactor.Y := TPasJSON.GetNumber(TPasJSONItemArray(JSONItem).Items[1], 1);
      DiffuseFactor.Z := TPasJSON.GetNumber(TPasJSONItemArray(JSONItem).Items[2], 1);
      DiffuseFactor.W := TPasJSON.GetNumber(TPasJSONItemArray(JSONItem).Items[3], 1);
    end;

    DiffuseTexture.Init;
    JSONItem := JsonSpecGloss.Properties['diffuseTexture'];
    if Assigned(JSONItem) and
       (JSONItem is TPasJSONItemObject) then
    begin
      DiffuseJson := TPasJSONItemObject(JSONItem);
      DiffuseTexture.Index := TPasJSON.GetInt64(DiffuseJson.Properties['index'], -1);
      DiffuseTexture.TexCoord := TPasJSON.GetInt64(DiffuseJson.Properties['texCoord'], 0);
      Exts := DiffuseJson.Properties['extensions'];
      if Exts is TPasJSONItemObject then // also checks Exts <> nil
        DiffuseTexture.TextureTransform := TPasJSONItemObject(Exts).Properties['KHR_texture_transform'];
    end;

    GlossinessFactor := TPasJSON.GetNumber(JsonSpecGloss.Properties['glossinessFactor'], 1);

    SpecularFactor := Vector3(1, 1, 1); // default
    JSONItem := JsonSpecGloss.Properties['specularFactor'];
    if Assigned(JSONItem) and
       (JSONItem is TPasJSONItemArray) and
       (TPasJSONItemArray(JSONItem).Count = 3) then
    begin
      SpecularFactor.X := TPasJSON.GetNumber(TPasJSONItemArray(JSONItem).Items[0], 1);
      SpecularFactor.Y := TPasJSON.GetNumber(TPasJSONItemArray(JSONItem).Items[1], 1);
      SpecularFactor.Z := TPasJSON.GetNumber(TPasJSONItemArray(JSONItem).Items[2], 1);
    end;

    SpecularGlossinessTexture.Init;
    JSONItem := JsonSpecGloss.Properties['specularGlossinessTexture'];
    if Assigned(JSONItem) and
      (JSONItem is TPasJSONItemObject) then
    begin
      SpecularGlossinessJson := TPasJSONItemObject(JSONItem);
      SpecularGlossinessTexture.Index := TPasJSON.GetInt64(SpecularGlossinessJson.Properties['index'], -1);
      SpecularGlossinessTexture.TexCoord := TPasJSON.GetInt64(SpecularGlossinessJson.Properties['texCoord'], 0);
      Exts := SpecularGlossinessJson.Properties['extensions'];
      if Exts is TPasJSONItemObject then // also checks Exts <> nil
        SpecularGlossinessTexture.TextureTransform := TPasJSONItemObject(Exts).Properties['KHR_texture_transform'];
    end;

    // convert to metallic-roughness
    ConvertSpecularGlossinessToMetallicRoughness(
      DiffuseFactor, SpecularFactor, GlossinessFactor,
      not SpecularGlossinessTexture.Empty);
    BaseColorTexture := DiffuseTexture;
    // ignore SpecularSpecularGlossinessTexture
  end;

var
  JsonSpecGlossItem: TPasJSONItem;
begin
  BaseColorFactor := Vector4FromGltf(Material.PBRMetallicRoughness.BaseColorFactor);

  BaseColorTexture.Init;
  BaseColorTexture.Index := Material.PBRMetallicRoughness.BaseColorTexture.Index;
  BaseColorTexture.TexCoord := Material.PBRMetallicRoughness.BaseColorTexture.TexCoord;
  BaseColorTexture.TextureTransform := Material.PBRMetallicRoughness.BaseColorTexture.Extensions.Properties['KHR_texture_transform'];

  MetallicFactor := Material.PBRMetallicRoughness.MetallicFactor;
  RoughnessFactor := Material.PBRMetallicRoughness.RoughnessFactor;

  MetallicRoughnessTexture.Init;
  MetallicRoughnessTexture.Index := Material.PBRMetallicRoughness.MetallicRoughnessTexture.Index;
  MetallicRoughnessTexture.TexCoord := Material.PBRMetallicRoughness.MetallicRoughnessTexture.TexCoord;
  MetallicRoughnessTexture.TextureTransform := Material.PBRMetallicRoughness.MetallicRoughnessTexture.Extensions.Properties['KHR_texture_transform'];

  { Read PBR specular-glossiness }

  JsonSpecGlossItem := Material.Extensions.Properties['KHR_materials_pbrSpecularGlossiness'];
  if Material.PBRMetallicRoughness.Empty and
     (JsonSpecGlossItem is TPasJSONItemObject) then
  begin
    WritelnWarning('Material "%s" has only PBR specular-glossiness parameters. We support it only partially (in particular specularGlossinessTexture is ignored). Better use metallic-roughness model.', [
      Material.Name
    ]);
    ReadSpecularGlossiness(TPasJSONItemObject(JsonSpecGlossItem));
  end;
end;

{ TPunctualLights ------------------------------------------------------------------ }

type
  { Load glTF punctual lights.
    Following glTF https://github.com/KhronosGroup/glTF/tree/master/extensions/2.0/Khronos/KHR_lights_punctual
    extension.
    Code was reworked from PasGLTF LoadLights in
    https://github.com/BeRo1985/pasgltf/blob/master/src/viewer/UnitGLTFOpenGL.pas }
  TPunctualLights = class
  strict private
    { Only instances of TAbstractLightNode here. }
    Lights: TX3DNodeList;
    procedure ReadLight(const LightObject: TPasJSONItemObject);
  public
    destructor Destroy; override;
    { Read document header. }
    procedure ReadHeader(const Document: TPasGLTF.TDocument);
    { Read glTF node, and optionally add stuff to given TTransformNode for this node. }
    procedure ReadNode(const Node: TPasGLTF.TNode; const Transform: TTransformNode);
  end;

destructor TPunctualLights.Destroy;
var
  I: Integer;
begin
  if Lights <> nil then
  begin
    for I := 0 to Lights.Count - 1 do
      Lights[I].FreeIfUnused;
    FreeAndNil(Lights);
  end;
  inherited;
end;

procedure TPunctualLights.ReadHeader(const Document: TPasGLTF.TDocument);
var
  KHRLightsPunctualItem, LightsItem, LightItem: TPasJSONItem;
  KHRLightsPunctualObject: TPasJSONItemObject;
  LightsArray: TPasJSONItemArray;
  LightIndex: Integer;
begin
  if Assigned(Document.Extensions) then
  begin
    KHRLightsPunctualItem := Document.Extensions.Properties['KHR_lights_punctual'];
    if Assigned(KHRLightsPunctualItem) and
       (KHRLightsPunctualItem is TPasJSONItemObject) then
    begin
      KHRLightsPunctualObject := TPasJSONItemObject(KHRLightsPunctualItem);
      LightsItem := KHRLightsPunctualObject.Properties['lights'];
      if Assigned(LightsItem) and
         (LightsItem is TPasJSONItemArray) then
      begin
        Lights := TX3DNodeList.Create(false);
        LightsArray := TPasJSONItemArray(LightsItem);
        for LightIndex := 0 to LightsArray.Count - 1 do
        begin
          LightItem := LightsArray.Items[LightIndex];
          if Assigned(LightItem) and
             (LightItem is TPasJSONItemObject) then
          begin
            ReadLight(TPasJSONItemObject(LightItem));
          end;
        end;
      end;
    end;
  end;
end;

procedure TPunctualLights.ReadLight(const LightObject: TPasJSONItemObject);

  { Read color from JSON, specified like light's color spec on
    https://github.com/KhronosGroup/glTF/tree/master/extensions/2.0/Khronos/KHR_lights_punctual
    dictates. }
  function ReadColor(const Item: TPasJSONItem; const DefaultColor: TCastleColorRGB): TCastleColorRGB;
  var
    ColorArray: TPasJSONItemArray;
    I: Integer;
  begin
    Result := DefaultColor;
    if Assigned(Item) and
       (Item is TPasJSONItemArray) then
    begin
      ColorArray := TPasJSONItemArray(Item);
      for I := 0 to Min(2, ColorArray.Count - 1) do
        Result.Data[I] := TPasJSON.GetNumber(ColorArray.Items[I], DefaultColor[I]);
    end;
  end;

const
  DefaultBeamWidth = 0.0;
  DefaultCutOffAngle = Pi * 0.25;
var
  SpotItem: TPasJSONItem;
  SpotObject: TPasJSONItemObject;
  TypeString: String;
  Light: TAbstractLightNode;
begin
  TypeString := TPasJSON.GetString(LightObject.Properties['type'], '');

  if TypeString = 'directional' then
  begin
    Light := TDirectionalLightNode.Create;
    TDirectionalLightNode(Light).Direction := Vector3(0, 0, -1);
  end else
  if TypeString = 'point' then
    Light := TPointLightNode.Create
  else
  if TypeString = 'spot' then
  begin
    Light := TSpotLightNode.Create;
    TSpotLightNode(Light).Direction := Vector3(0, 0, -1);

    SpotItem := LightObject.Properties['spot'];
    if Assigned(SpotItem) and
       (SpotItem is TPasJSONItemObject) then
    begin
      SpotObject := TPasJSONItemObject(SpotItem);
      TSpotLightNode(Light).BeamWidth := TPasJSON.GetNumber(SpotObject.Properties['innerConeAngle'], DefaultBeamWidth);
      TSpotLightNode(Light).CutOffAngle := TPasJSON.GetNumber(SpotObject.Properties['outerConeAngle'], DefaultCutOffAngle);
    end else
    begin
      TSpotLightNode(Light).BeamWidth := DefaultBeamWidth;
      TSpotLightNode(Light).CutOffAngle := DefaultCutOffAngle;
    end;
  end else
  begin
    WritelnWarning('Invalid glTF light type "%s"', [TypeString]);
    Exit;
  end;

  Light.Global := true;
  Light.X3DName := TPasJSON.GetString(LightObject.Properties['name'], '');
  { Note that glTF intensity may be very large according to KHR_lights_punctual
    (there is no upper limit, since in physics it has no upper limit).
    And Blender can indeed set it to a very large value, like 1000 .
    This is not a problem for CGE,
    and X3D >= 4.0 also allows any large intensity.
    (only X3D 3 and VRML limited it to [0..1] range). }
  Light.Intensity := TPasJSON.GetNumber(LightObject.Properties['intensity'], 1);
  Light.Color := ReadColor(LightObject.Properties['color'], WhiteRGB);

  if Light is TAbstractPositionalLightNode then
  begin
    // TODO: falloff to this range will not be as specified by glTF
    TAbstractPositionalLightNode(Light).Radius := TPasJSON.GetNumber(LightObject.Properties['range'], 0);
    // glTF expresses "no range" as 0, we express it as -1 in X3D
    if TAbstractPositionalLightNode(Light).Radius = 0 then
      TAbstractPositionalLightNode(Light).Radius := -1;

    { Following KHR_lights_punctual: """When undefined, range is assumed
      to be infinite and the light should attenuate according to inverse square law."""
      Simply using this attenuation makes us correct, e.g. rendering matches
      https://gltf-viewer.donmccurdy.com/ (testcase: fps_game level,
      demo-models/gltf/punctual_lights/ ).

      Note that without this, X3D by default makes no attenuation,
      which would be bad with large intensity of lights (the scene would be incredibly bright).

      TODO: When range is defined, we should make a different falloff according to
      KHR_lights_punctual. }
    TAbstractPositionalLightNode(Light).Attenuation := Vector3(0, 0, 1);
  end;

  Lights.Add(Light);
end;

procedure TPunctualLights.ReadNode(const Node: TPasGLTF.TNode; const Transform: TTransformNode);
var
  LightIndex: Int64;
  KHRLightsPunctualItem: TPasJSONItem;
  KHRLightsPunctualObject: TPasJSONItemObject;
begin
  if (Lights <> nil) and Assigned(Node.Extensions) then
  begin
    KHRLightsPunctualItem := Node.Extensions.Properties['KHR_lights_punctual'];
    if Assigned(KHRLightsPunctualItem) and
       (KHRLightsPunctualItem is TPasJSONItemObject) then
    begin
      KHRLightsPunctualObject := TPasJSONItemObject(KHRLightsPunctualItem);
      LightIndex := TPasJSON.GetInt64(KHRLightsPunctualObject.Properties['light'], -1);
      if Between(LightIndex, 0, Lights.Count - 1) then
        Transform.AddChildren(Lights[LightIndex] as TAbstractLightNode)
      else
        WritelnWarning('Invalid light index %d', [LightIndex]);
    end;
  end;
end;

{ TTextureTransforms --------------------------------------------------------- }

type
  { To connect glTF idea of texture transformations (each textureInfo can
    have texture transformation) with X3D 4 (each mapping can have texture transformation),
    this collects current texture transformation requirements.

    TODO: We could support more even without extending X3D:
    different tex coords could have different transformations. }
  TTextureTransforms = class
  strict private
    HasAny: Boolean;
  public
    SingleTextureTransform: TTextureTransformNode;

    { Mark that given TexCoords have to be transformed with given TTextureTransformNode
      (which may be @nil).

      Ignored when TexCoords = '' (this means we don't have a texture, ReadTexture returns
      mapping = '' then).

      When TextureTransform = nil means that these tex coords should not be transformed.
      (This is still valuable information that you should pass for each texture.) }
    procedure TransformCoords(const TexCoord: String; TextureTransform: TTextureTransformNode);
  end;

procedure TTextureTransforms.TransformCoords(const TexCoord: String; TextureTransform: TTextureTransformNode);
begin
  if HasAny then
  begin
    if SingleTextureTransform <> TextureTransform then
    begin
      if (SingleTextureTransform <> nil) and
         (TextureTransform <> nil) and
         TVector2.PerfectlyEquals(SingleTextureTransform.FdTranslation.Value, TextureTransform.FdTranslation.Value) and
         TVector2.PerfectlyEquals(SingleTextureTransform.FdScale.Value, TextureTransform.FdScale.Value) and
         (SingleTextureTransform.FdRotation.Value = TextureTransform.FdRotation.Value) then
      begin
        { Ignore the difference, contents of TTextureTransformNode are equal. }
        FreeIfUnusedAndNil(TextureTransform);
        Exit;
      end;
      WritelnWarning('TODO: Textures within material have different texture transformation, not supported now');
      FreeIfUnusedAndNil(SingleTextureTransform);
    end;
  end;

  HasAny := true;
  SingleTextureTransform := TextureTransform;
end;

{ X3D utilities -------------------------------------------------------------- }

{ Does Node have a parent that is TSkinNode, meaning it is directly a child
  of TSkinNode (e.g. in TSkinNode.FdSkeleton or TSkinNode.FdShapes).
  @nil if none. }
function HasParentSkin(const Node: TX3DNode): TSkinNode;
var
  I: Integer;
begin
  Result := nil;
  for I := 0 to Node.ParentFieldsCount - 1 do
    if Node.ParentFieldsNode[I] is TSkinNode then
      Exit(TSkinNode(Node.ParentFieldsNode[I]));
end;

{ LoadGltf ------------------------------------------------------------------- }

{ Main routine that converts glTF -> X3D nodes, doing most of the work. }
function LoadGltf(const Stream: TStream; const BaseUrl: String;
  const LoadOptions: TCastleSceneLoadOptions): TX3DRootNode;
var
  Document: TPasGLTF.TDocument;
  // Current scene from Document.Scenes
  SceneGltf: TPasGLTF.TScene;
  // List of TGltfAppearanceNode nodes, ordered just list glTF materials
  Appearances: TX3DNodeList;
  { List of TTransformNode nodes, ordered just list glTF nodes.
    Only initialized (non-nil and enough Count) for nodes that we created in ReadNode. }
  Nodes: TX3DNodeList;
  { Parent of all loaded Nodes, represents loaded glTF "scene".
    (don't confuse with unrelated CGE term TCastleScene.) }
  CurrentScene: TGroupNode;
  { List of X3D nodes to be EXPORTed from the glTF scene,
    so that outer X3D can IMPORT them and use.
    Nodes with X3DName = '' on this list are ignored.
    Everything on Appearances, Nodes, Animations is already EXPORTed too. }
  ExportNodes: TX3DNodeList;
  DefaultAppearance: TGltfAppearanceNode;
  SkinsToInitialize: TSkinToInitializeList;
  Animations: TAnimationList;
  Lights: TPunctualLights;

  procedure ReadHeader;
  const
    SupportedExtensions: array [0..4] of String = (
      'KHR_materials_pbrSpecularGlossiness',
      'KHR_texture_transform',
      'KHR_lights_punctual',
      'KHR_materials_unlit',
      'KHR_node_visibility'
    );
  var
    ExtRequired: String;
  begin
    // too verbose to be done by default
    (*
    WritelnLogMultiline('glTF', Format(
      'Asset.Copyright: %s' + NL +
      'Asset.Generator: %s' + NL +
      'Asset.MinVersion: %s' + NL +
      'Asset.Version: %s' + NL +
      'Asset.Empty: %s' + NL +
      'Accessors: %d' + NL +
      'Animations: %d' + NL +
      'Buffers: %d' + NL +
      'BufferViews: %d' + NL +
      'Cameras: %d' + NL +
      'Images: %d' + NL +
      'Materials: %d' + NL +
      'Meshes: %d' + NL +
      'Nodes: %d' + NL +
      'Samplers: %d' + NL +
      'Scenes: %d' + NL +
      'Skins: %d' + NL +
      'Textures: %d' + NL +
      'ExtensionsUsed: %s' + NL +
      'ExtensionsRequired: %s' + NL +
      '', [
        Document.Asset.Copyright,
        Document.Asset.Generator,
        Document.Asset.MinVersion,
        Document.Asset.Version,
        BoolToStr(Document.Asset.Empty, true),

        Document.Accessors.Count,
        Document.Animations.Count,
        Document.Buffers.Count,
        Document.BufferViews.Count,
        Document.Cameras.Count,
        Document.Images.Count,
        Document.Materials.Count,
        Document.Meshes.Count,
        Document.Nodes.Count,
        Document.Samplers.Count,
        Document.Scenes.Count,
        Document.Skins.Count,
        Document.Textures.Count,
        Document.ExtensionsUsed.Text,
        Document.ExtensionsRequired.Text
      ])
    );
    *)
    for ExtRequired in Document.ExtensionsRequired do
      if ArrayPosStr(ExtRequired, SupportedExtensions) = -1 then
        WritelnWarning('Required extension "%s" not supported by glTF reader', [ExtRequired]);
  end;

  { Read glTF "extras" item, with given key and value (JSON array), into X3D "metadata" information. }
  procedure ReadMetadataKeyValueFromArray(const Key: String; const JsonArray: TPasJSONItemArray; const Node: TAbstractNode);
  var
    J: Integer;
  begin
    if JsonArray.Count > 0 then // we ignore empty arrays, as their metadata type is unknown
    begin
      if JsonArray[0] is TPasJSONItemString then
      begin
        Node.MetadataStringArray[Key, JsonArray.Count - 1] := ''; // set array size
        for J := 0 to JsonArray.Count - 1 do
        begin
          if not (JsonArray[J] is TPasJSONItemString) then
          begin
            WritelnWarning('Cannot read glTF extra "%s" index %d, different type than 1st array item', [
              Key,
              J
            ]);
            Continue;
          end;
          Node.MetadataStringArray[Key, J] := (JsonArray[J] as TPasJSONItemString).Value;
        end;
      end else
      if JsonArray[0] is TPasJSONItemBoolean then
      begin
        Node.MetadataBooleanArray[Key, JsonArray.Count - 1] := false; // set array size
        for J := 0 to JsonArray.Count - 1 do
        begin
          if not (JsonArray[J] is TPasJSONItemBoolean) then
          begin
            WritelnWarning('Cannot read glTF extra "%s" index %d, different type than 1st array item', [
              Key,
              J
            ]);
            Continue;
          end;
          Node.MetadataBooleanArray[Key, J] := (JsonArray[J] as TPasJSONItemBoolean).Value;
        end;
      end else
      if JsonArray[0] is TPasJSONItemNumber then
      begin
        Node.MetadataDoubleArray[Key, JsonArray.Count - 1] := 0; ; // set array size
        for J := 0 to JsonArray.Count - 1 do
        begin
          if not (JsonArray[J] is TPasJSONItemNumber) then
          begin
            WritelnWarning('Cannot read glTF extra "%s" index %d, different type than 1st array item', [
              Key,
              J
            ]);
            Continue;
          end;
          Node.MetadataDoubleArray[Key, J] := (JsonArray[J] as TPasJSONItemNumber).Value;
        end;
      end else
      begin
        { Read unknown data types as JSON string.
        WritelnWarning('Cannot read glTF extra "%s", unexpected type inside array %s', [
          Key,
          JsonArray[0].ClassName
        ]);
        }

        Node.MetadataStringArray[Key, JsonArray.Count - 1] := ''; // set array size
        for J := 0 to JsonArray.Count - 1 do
        begin
          Node.MetadataStringArray[Key, J] := TPasJSON.Stringify(JsonArray[J]);
          { WritelnWarning('Saving glTF extra "%s" index %d as JSON string, unhandled type %s, saved as "%s"', [
            Key,
            J,
            JsonArray[J].ClassName,
            Node.MetadataStringArray[Key, J]
          ]); }
        end;
      end;
    end;
  end;

  { Read glTF "extras" item, with given key and value (JSON object), into X3D "metadata" information.
    Testcase: https://github.com/KhronosGroup/3DC-Certification/tree/main/models/AnalyticalCubes }
  procedure ReadMetadataKeyValueFromObject(const Key: String; const JsonObject: TPasJSONItemObject; const Node: TAbstractNode);
  var
    MetadataSet: TMetadataSetNode;
    StrNode: TMetadataStringNode;
    BoolNode: TMetadataBooleanNode;
    DoubleNode: TMetadataDoubleNode;
    I: Integer;
  begin
    { TODO: It would be better to use recursion here to do read metadata. }
    MetadataSet := TMetadataSetNode.Create;
    MetadataSet.NameField := Key;
    Node.InternalInsertMetadata(MetadataSet);

    for I := 0 to JsonObject.Count - 1 do
    begin
      if JsonObject.Values[I] is TPasJSONItemString then
      begin
        StrNode := TMetadataStringNode.Create;
        StrNode.NameField := JsonObject.Keys[I];
        StrNode.SetValue([TPasJSONItemString(JsonObject.Values[I]).Value]);
        MetadataSet.FdValue.Add(StrNode);
      end else
      if JsonObject.Values[I] is TPasJSONItemBoolean then
      begin
        BoolNode := TMetadataBooleanNode.Create;
        BoolNode.NameField := JsonObject.Keys[I];
        BoolNode.SetValue([TPasJSONItemBoolean(JsonObject.Values[I]).Value]);
        MetadataSet.FdValue.Add(BoolNode);
      end else
      if JsonObject.Values[I] is TPasJSONItemNumber then
      begin
        DoubleNode := TMetadataDoubleNode.Create;
        DoubleNode.NameField := JsonObject.Keys[I];
        DoubleNode.SetValue([TPasJSONItemNumber(JsonObject.Values[I]).Value]);
        MetadataSet.FdValue.Add(DoubleNode);
      end else
      begin
        { Anything else, like TPasJSONItemNull or TPasJSONItemObject,
          convert to JSON string, and save like that to X3D metadata. }
        StrNode := TMetadataStringNode.Create;
        StrNode.NameField := JsonObject.Keys[I];
        StrNode.SetValue([TPasJSON.Stringify(JsonObject.Values[I])]);
        MetadataSet.FdValue.Add(StrNode);

        {
        WritelnWarning('Saving glTF object "%s" inside extra metadata, field "%s", unhandled type %s as JSON string, saved as "%s"', [
          Key,
          JsonObject.Keys[I],
          JsonObject.Values[I].ClassName,
          TPasJSON.Stringify(JsonObject.Values[I])
        ]);
        }

        {
        WritelnWarning('Cannot read glTF object "%s" inside extra metadata, field "%s", unhandled type %s', [
          Key,
          JsonObject.Keys[I],
          JsonObject.Values[I].ClassName
        ]);
        }
      end;
    end;
  end;

  { Read glTF "extras" into X3D "metadata" information. }
  procedure ReadMetadata(const Extras: TPasJSONItemObject; const Node: TAbstractNode);
  var
    I: Integer;
    Key: String;
  begin
    for I := 0 to Extras.Count - 1 do
    begin
      Key := Extras.Keys[I];
      if Extras.Values[I] is TPasJSONItemString then
        Node.MetadataString[Key] := TPasJSONItemString(Extras.Values[I]).Value
      else
      if Extras.Values[I] is TPasJSONItemBoolean then
        Node.MetadataBoolean[Key] := TPasJSONItemBoolean(Extras.Values[I]).Value
      else
      if Extras.Values[I] is TPasJSONItemNumber then
        Node.MetadataDouble[Key] := TPasJSONItemNumber(Extras.Values[I]).Value
      else
      if Extras.Values[I] is TPasJSONItemArray then
        ReadMetadataKeyValueFromArray(Key, TPasJSONItemArray(Extras.Values[I]), Node)
      else
      if Extras.Values[I] is TPasJSONItemObject then
        ReadMetadataKeyValueFromObject(Key, TPasJSONItemObject(Extras.Values[I]), Node)
      else
      begin
        WritelnWarning('Cannot read glTF extra "%s", unexpected type %s', [
          Key,
          Extras.Values[I].ClassName
        ]);
      end;
    end;
  end;

  function ReadTextureWrap(const Wrap: TPasGLTF.TSampler.TWrappingMode): TBoundaryMode;
  begin
    case Wrap of
      TPasGLTF.TSampler.TWrappingMode.Repeat_       : Result := bmRepeat;
      TPasGLTF.TSampler.TWrappingMode.ClampToEdge   : Result := bmClampToEdge;
      TPasGLTF.TSampler.TWrappingMode.MirroredRepeat: Result := bmMirroredRepeat;
      else raise EInternalError.Create('Unexpected glTF wrap');
    end;
  end;

  function ReadMinificationFilter(const Filter: TPasGLTF.TSampler.TMinFilter): TAutoMinificationFilter;
  begin
    case Filter of
      TPasGLTF.TSampler.TMinFilter.None                : Result := minDefault;
      TPasGLTF.TSampler.TMinFilter.Nearest             : Result := minNearest;
      TPasGLTF.TSampler.TMinFilter.Linear              : Result := minLinear;
      TPasGLTF.TSampler.TMinFilter.NearestMipMapNearest: Result := minNearestMipmapNearest;
      TPasGLTF.TSampler.TMinFilter.LinearMipMapNearest : Result := minLinearMipmapNearest;
      TPasGLTF.TSampler.TMinFilter.NearestMipMapLinear : Result := minNearestMipmapLinear;
      TPasGLTF.TSampler.TMinFilter.LinearMipMapLinear  : Result := minLinearMipmapLinear;
      else raise EInternalError.Create('Unexpected glTF minification filter');
    end;
  end;

  function ReadMagnificationFilter(const Filter: TPasGLTF.TSampler.TMagFilter): TAutoMagnificationFilter;
  begin
    case Filter of
      TPasGLTF.TSampler.TMagFilter.None   : Result := magDefault;
      TPasGLTF.TSampler.TMagFilter.Nearest: Result := magNearest;
      TPasGLTF.TSampler.TMagFilter.Linear : Result := magLinear;
      else raise EInternalError.Create('Unexpected glTF magnification filter');
    end;
  end;

  function FixTextureUrl(const Url: String): String;
  begin
    Result := Url;

    { Workaround https://github.com/castle-engine/castle-engine/issues/339 }
    if Pos('\', Result) <> 0 then
    begin
      WritelnWarning('URL in glTF contains a backslash "\", assuming that slash was meant "/": "%s"', [
        Result
      ]);
      StringReplaceAllVar(Result, '\', '/');
    end;
  end;

  { Read glTF texture transform from KHR_texture_transform JSON item following
    https://github.com/KhronosGroup/glTF/tree/main/extensions/2.0/Khronos/KHR_texture_transform .
    Input GltfTextureTransform may be @nil or not even TPasJSONItemObject.
    May return @nil if no texture transformation.

    Note: glTF texture V coordinates go down, not up, as in CGE and X3D.
    But we don't need to do anything about it here, because we are flipping the textures,
    so there's no need to e.g. flip offset.y in KHR_texture_transform .
  }
  function ReadTextureTransform(const GltfTextureTransform: TPasJSONItem): TTextureTransformNode;
  var
    TextureTransformJson: TPasJSONItemObject;
    Offset, Scale: TPasJSONItem;
  begin
    Result := nil;
    if GltfTextureTransform is TPasJSONItemObject then
    begin
      TextureTransformJson := TPasJSONItemObject(GltfTextureTransform);
      Result := TTextureTransformNode.Create;

      Offset := TextureTransformJson.Properties['offset'];
      if (Offset is TPasJSONItemArray) and (TPasJSONItemArray(Offset).Count = 2) then
        Result.FdTranslation.Value := Vector2(
          TPasJSON.GetNumber(TPasJSONItemArray(Offset).Items[0], 0.0),
          TPasJSON.GetNumber(TPasJSONItemArray(Offset).Items[1], 0.0)
        );

      Result.FdRotation.Value := -TPasJSON.GetNumber(TextureTransformJson.Properties['rotation'], 0);

      Scale := TextureTransformJson.Properties['scale'];
      if (Scale is TPasJSONItemArray) and (TPasJSONItemArray(Scale).Count = 2) then
        Result.FdScale.Value := Vector2(
          TPasJSON.GetNumber(TPasJSONItemArray(Scale).Items[0], 1.0),
          TPasJSON.GetNumber(TPasJSONItemArray(Scale).Items[1], 1.0)
        );
    end;
  end;

  procedure ReadTexture(const GltfTextureAtMaterial: TTexture;
    out Texture: TAbstractTexture2DNode; out TexMapping: String;
    const TextureTransforms: TTextureTransforms); overload;
  var
    GltfTexture: TPasGLTF.TTexture;
    GltfImage: TPasGLTF.TImage;
    GltfSampler: TPasGLTF.TSampler;
    TextureProperties: TTexturePropertiesNode;
    Stream: TMemoryStream;
    TexCoord, OverrideTexCoord: TPasGLTFSizeInt;
    TextureTransform: TTextureTransformNode;
  begin
    Texture := nil;
    TextureTransform := nil;
    GltfImage := nil;
    TexMapping := ''; // for no texture, use empty mapping, to keep output X3D simple

    if not GltfTextureAtMaterial.Empty then
    begin
      if GltfTextureAtMaterial.Index < Document.Textures.Count then
      begin
        GltfTexture := Document.Textures[GltfTextureAtMaterial.Index];

        if Between(GltfTexture.Source, 0, Document.Images.Count - 1) then
        begin
          GltfImage := Document.Images[GltfTexture.Source];
          if GltfImage.Uri <> '' then
          begin
            if FfmpegVideoMimeType(UriMimeType(GltfImage.Uri), false) then
            begin
              Texture := TMovieTextureNode.Create('', BaseUrl);
              TMovieTextureNode(Texture).SetUrl([FixTextureUrl(GltfImage.Uri)]);
              if CastleX3dExtensions then
                TMovieTextureNode(Texture).FlipVertically := true;
              TMovieTextureNode(Texture).Loop := true;
            end else
            begin
              Texture := TImageTextureNode.Create('', BaseUrl);
              TImageTextureNode(Texture).SetUrl([FixTextureUrl(GltfImage.Uri)]);

              { glTF specification defines (0,0) texture coord to be
                at top-left corner, while X3D and OpenGL and OpenGLES expect it be
                at bottom-left corner.
                See
                https://castle-engine.io/x3d_implementation_texturing_extensions.php#section_flip_vertically
                for a detailed discussion.

                So we flip the textures.
                This way we can use original texture coordinates from glTF
                file (no need to process them, by doing "y := 1 - y"). }
              if CastleX3dExtensions then
                TImageTextureNode(Texture).FlipVertically := true;
            end;
          end else
          if GltfImage.BufferView >= 0 then
          begin
            { Use GltfImage.GetResourceData to load from buffer
              (instead of an external file). In particular, this is necessary to
              support GLB format with textures.

              Note that we use GltfImage.GetResourceData only when
              GltfImage.BufferView was set. Otherwise, we want to interpret URI
              by CGE code, thus allowing to read files using our Download()
              that understands also http/https, castle-data, castle-android-assets etc.
            }
            Stream := TMemoryStream.Create;
            try
              GltfImage.GetResourceData(Stream);
              Stream.Position := 0;

              { TODO: In case this is a DDS/KTX file, by using LoadImage
                we lose information about additional mipmaps,
                cubemap faces etc. }

              Texture := TPixelTextureNode.Create;
              try
                TPixelTextureNode(Texture).FdImage.Value :=
                  LoadImage(Stream, GltfImage.MimeType, []);
              except
                on E: Exception do
                  WritelnWarning('glTF', 'Cannot load the texture from glTF binary buffer with mime type %s: %s',
                    [GltfImage.MimeType, ExceptMessage(E)]);
              end;

              { Same reason as for TImageTextureNode.FlipVertically above:
                glTF specification defines (0,0) texture coord to be
                at top-left corner. }
              if CastleX3dExtensions then
                TPixelTextureNode(Texture).FdImage.Value.FlipVertical;
            finally FreeAndNil(Stream) end;
          end;
        end;

        if Texture <> nil then // above clause succeded in reading Texture
        begin
          { Use glTF name for X3D node name. }
          if GltfImage <> nil then
            Texture.X3DName := GltfImage.Name;

          TexCoord := GltfTextureAtMaterial.TexCoord;

          { Allow KHR_texture_transform to override texture coordinates,
            if it specifies texCoord. }
          if GltfTextureAtMaterial.TextureTransform is TPasJSONItemObject then
          begin
            OverrideTexCoord := TPasJSON.GetInt64(TPasJSONItemObject(GltfTextureAtMaterial.TextureTransform).Properties['texCoord'], -1);
            if OverrideTexCoord <> -1 then
              TexCoord := OverrideTexCoord;
          end;

          TexMapping := 'TEXCOORD_' + IntToStr(TexCoord);

          // read wrap and filtering options
          if Between(GltfTexture.Sampler, 0, Document.Samplers.Count - 1) then
          begin
            GltfSampler := Document.Samplers[GltfTexture.Sampler];

            if (GltfSampler.WrapS <> TPasGLTF.TSampler.TWrappingMode.Repeat_) or
               (GltfSampler.WrapT <> TPasGLTF.TSampler.TWrappingMode.Repeat_) or
               (GltfSampler.MinFilter <> TPasGLTF.TSampler.TMinFilter.None) or
               (GltfSampler.MagFilter <> TPasGLTF.TSampler.TMagFilter.None) then
            begin
              TextureProperties := TTexturePropertiesNode.Create;
              TextureProperties.MinificationFilter := ReadMinificationFilter(GltfSampler.MinFilter);
              TextureProperties.MagnificationFilter := ReadMagnificationFilter(GltfSampler.MagFilter);
              TextureProperties.BoundaryModeS := ReadTextureWrap(GltfSampler.WrapS);
              TextureProperties.BoundaryModeT := ReadTextureWrap(GltfSampler.WrapT);
              Texture.TextureProperties := TextureProperties;
            end;
          end;

          TextureTransform := ReadTextureTransform(GltfTextureAtMaterial.TextureTransform);
          TextureTransforms.TransformCoords(TexMapping, TextureTransform);
        end;
      end;
    end;
  end;

  procedure ReadTexture(const GltfTextureAtMaterial: TPasGLTF.TMaterial.TTexture;
    out Texture: TAbstractTexture2DNode; out TexMapping: String;
    const TextureTransforms: TTextureTransforms); overload;
  var
    TextureRec: TTexture;
  begin
    TextureRec.Init;
    TextureRec.Index := GltfTextureAtMaterial.Index;
    TextureRec.TexCoord := GltfTextureAtMaterial.TexCoord;
    TextureRec.TextureTransform := GltfTextureAtMaterial.Extensions.Properties['KHR_texture_transform'];
    ReadTexture(TextureRec, Texture, TexMapping, TextureTransforms);
  end;

  function ReadPhongMaterial(const Material: TPasGLTF.TMaterial;
    const TexTransforms: TTextureTransforms): TMaterialNode;
  var
    PbrMetallicRoughness: TPbrMetallicRoughness;
    BaseColorTexture, NormalTexture, EmissiveTexture: TAbstractTexture2DNode;
    BaseColorTextureMapping, NormalTextureMapping, EmissiveTextureMapping: String;
    // MetallicFactor, RoughnessFactor: Single;
  begin
    PbrMetallicRoughness.Read(Material);

    Result := TMaterialNode.Create;
    Result.DiffuseColor := PbrMetallicRoughness.BaseColorFactor.XYZ;
    Result.Transparency := OpacityToTransparency(PbrMetallicRoughness.BaseColorFactor.W);
    Result.EmissiveColor := Vector3FromGltf(Material.EmissiveFactor);

    // Metallic/roughness conversion idea from X3DOM.
    // Gives weird artifacts on some samples (Duck, FlightHelmet) so not used now.
    (*
    MetallicFactor := PbrMetallicRoughness.MetallicFactor;
    RoughnessFactor := PbrMetallicRoughness.RoughnessFactor;
    Result.SpecularColor := Vector3(
      Lerp(MetallicFactor, 0.04, BaseColorFactor.X),
      Lerp(MetallicFactor, 0.04, BaseColorFactor.Y),
      Lerp(MetallicFactor, 0.04, BaseColorFactor.Z)
    );
    Result.Shininess := 1 - RoughnessFactor;
    *)

    ReadTexture(PbrMetallicRoughness.BaseColorTexture, BaseColorTexture, BaseColorTextureMapping, TexTransforms);
    Result.DiffuseTexture := BaseColorTexture;
    Result.DiffuseTextureMapping := BaseColorTextureMapping;

    ReadTexture(Material.NormalTexture,
      NormalTexture, NormalTextureMapping, TexTransforms);
    Result.NormalTexture := NormalTexture;
    Result.NormalTextureMapping := NormalTextureMapping;

    if not Material.NormalTexture.Empty then
      Result.NormalScale := Material.NormalTexture.Scale;

    ReadTexture(Material.EmissiveTexture,
      EmissiveTexture, EmissiveTextureMapping, TexTransforms);
    Result.EmissiveTexture := EmissiveTexture;
    Result.EmissiveTextureMapping := EmissiveTextureMapping;
  end;

  function ReadPhysicalMaterial(const Material: TPasGLTF.TMaterial;
    const TexTransforms: TTextureTransforms): TPhysicalMaterialNode;
  var
    PbrMetallicRoughness: TPbrMetallicRoughness;
    BaseColorTexture, NormalTexture, EmissiveTexture, MetallicRoughnessTexture, OcclusionTexture: TAbstractTexture2DNode;
    BaseColorTextureMapping, NormalTextureMapping, EmissiveTextureMapping, MetallicRoughnessTextureMapping, OcclusionTextureMapping: String;
  begin
    PbrMetallicRoughness.Read(Material);

    Result := TPhysicalMaterialNode.Create;
    Result.BaseColor := PbrMetallicRoughness.BaseColorFactor.XYZ;
    Result.Transparency := OpacityToTransparency(PbrMetallicRoughness.BaseColorFactor.W);
    Result.Metallic := PbrMetallicRoughness.MetallicFactor;
    Result.Roughness := PbrMetallicRoughness.RoughnessFactor;
    Result.EmissiveColor := Vector3FromGltf(Material.EmissiveFactor);

    ReadTexture(PbrMetallicRoughness.BaseColorTexture,
      BaseColorTexture, BaseColorTextureMapping, TexTransforms);
    Result.BaseTexture := BaseColorTexture;
    Result.BaseTextureMapping := BaseColorTextureMapping;

    ReadTexture(Material.NormalTexture,
      NormalTexture, NormalTextureMapping, TexTransforms);
    Result.NormalTexture := NormalTexture;
    Result.NormalTextureMapping := NormalTextureMapping;

    ReadTexture(Material.EmissiveTexture,
      EmissiveTexture, EmissiveTextureMapping, TexTransforms);
    Result.EmissiveTexture := EmissiveTexture;
    Result.EmissiveTextureMapping := EmissiveTextureMapping;

    ReadTexture(PbrMetallicRoughness.MetallicRoughnessTexture,
      MetallicRoughnessTexture, MetallicRoughnessTextureMapping, TexTransforms);
    Result.MetallicRoughnessTexture := MetallicRoughnessTexture;
    Result.MetallicRoughnessTextureMapping := MetallicRoughnessTextureMapping;

    ReadTexture(Material.OcclusionTexture,
      OcclusionTexture, OcclusionTextureMapping, TexTransforms);
    Result.OcclusionTexture := OcclusionTexture;
    Result.OcclusionTextureMapping := OcclusionTextureMapping;
    Result.OcclusionStrength := Material.OcclusionTexture.Strength;
  end;

  { Read glTF unlit material, see
    https://github.com/KhronosGroup/glTF/tree/master/extensions/2.0/Khronos/KHR_materials_unlit .
    Note that baseColor/Texture is converted to X3D emissiveColor/Texture. }
  function ReadUnlitMaterial(const Material: TPasGLTF.TMaterial;
    const TexTransforms: TTextureTransforms): TUnlitMaterialNode;
  var
    BaseColorFactor: TVector4;
    BaseColorTexture, NormalTexture: TAbstractTexture2DNode;
    BaseColorTextureMapping, NormalTextureMapping: String;
  begin
    BaseColorFactor := Vector4FromGltf(Material.PBRMetallicRoughness.BaseColorFactor);

    Result := TUnlitMaterialNode.Create;
    Result.EmissiveColor := BaseColorFactor.XYZ;
    Result.Transparency := OpacityToTransparency(BaseColorFactor.W);

    ReadTexture(Material.PBRMetallicRoughness.BaseColorTexture,
      BaseColorTexture, BaseColorTextureMapping, TexTransforms);
    Result.EmissiveTexture := BaseColorTexture;
    Result.EmissiveTextureMapping := BaseColorTextureMapping;

    { We read normal texture, even though it isn't *usually* useful for UnlitMaterial.
      But it makes sense when geometry has TextureCoordinateGenerator
      that depends on normal info.
      And both glTF and X3Dv4 allow normal texture even in case of unlit materials. }
    ReadTexture(Material.NormalTexture,
      NormalTexture, NormalTextureMapping, TexTransforms);
    Result.NormalTexture := NormalTexture;
    Result.NormalTextureMapping := NormalTextureMapping;
  end;

  function GltfPhongMaterials: Boolean;
  begin
    Result := GltfForcePhongMaterials or
      ((LoadOptions <> nil) and LoadOptions.GltfPhongMaterials);
  end;

  function ReadAppearance(const Material: TPasGLTF.TMaterial): TGltfAppearanceNode;
  var
    AlphaMode: TAlphaMode;
    TexTransforms: TTextureTransforms;
  begin
    Result := TGltfAppearanceNode.Create(Material.Name);

    TexTransforms := TTextureTransforms.Create;
    try
      if Material.Extensions.Properties['KHR_materials_unlit'] <> nil then
        Result.Material := ReadUnlitMaterial(Material, TexTransforms)
      else
      if GltfPhongMaterials then
        Result.Material := ReadPhongMaterial(Material, TexTransforms)
      else
        Result.Material := ReadPhysicalMaterial(Material, TexTransforms);
      ReadMetadata(Material.Extras, Result.Material);

      // read common material properties, that make sense in case of all material type
      Result.DoubleSided := Material.DoubleSided;

      // read alpha channel treatment
      case Material.AlphaMode of
        TPasGLTF.TMaterial.TAlphaMode.Opaque: AlphaMode := amOpaque;
        TPasGLTF.TMaterial.TAlphaMode.Blend : AlphaMode := amBlend;
        TPasGLTF.TMaterial.TAlphaMode.Mask  : AlphaMode := amMask;
        {$ifndef COMPILER_CASE_ANALYSIS}
        else raise EInternalError.Create('Unexpected glTF Material.AlphaMode value');
        {$endif}
      end;
      Result.AlphaMode := AlphaMode;
      Result.AlphaCutOff := Material.AlphaCutOff;

      Result.TextureTransform := TexTransforms.SingleTextureTransform;
    finally FreeAndNil(TexTransforms) end;
  end;

  procedure FixAppearances;
  var
    I: Integer;
    App: TGltfAppearanceNode;
    Mat: TPhysicalMaterialNode;
  begin
    for I := 0 to Appearances.Count - 1 do
    begin
      App := Appearances[I] as TGltfAppearanceNode;
      { When rendering unlit points and lines, glTF says to sum base and emissive color,
        see https://registry.khronos.org/glTF/specs/2.0/glTF-2.0.html#point-and-line-materials .
        X3D doesn't do this, as it is a bit weird (we also don't always have "base", our
        UnlitMaterial just has emissive).
        As a crude fix, we correct materials that we know are only used by unlit things,
        to have better emissiveColor. }
      if App.Used and (not App.UsedAsLit) and (App.Material is TPhysicalMaterialNode) then
      begin
        Mat := TPhysicalMaterialNode(App.Material);
        Mat.EmissiveColor := Mat.EmissiveColor + Mat.BaseColor;
      end;
    end;
  end;

  function AccessorTypeToStr(const AccessorType: TPasGLTF.TAccessor.TType): String;
  begin
    Result := GetEnumName(TypeInfo(TPasGLTF.TAccessor.TType), Ord(AccessorType));
  end;

  function PrimitiveModeToStr(const Mode: TPasGLTF.TMesh.TPrimitive.TMode): String;
  begin
    Result := GetEnumName(TypeInfo(TPasGLTF.TMesh.TPrimitive.TMode), Ord(Mode));
  end;

  function GetAccessor(const AccessorIndex: Integer): TPasGLTF.TAccessor;
  begin
    if AccessorIndex < Document.Accessors.Count then
      Result := Document.Accessors[AccessorIndex]
    else
    begin
      Result := nil;
      WritelnWarning('glTF', 'Missing glTF accessor (index %d, but we only have %d accessors)',
        [AccessorIndex, Document.Accessors.Count]);
    end;
  end;

  { The argument ForVertex addresses this statement of the glTF spec:
    """
    For performance and compatibility reasons, each element of
    a vertex attribute must be aligned to 4-byte boundaries
    inside bufferView
    """ }

  procedure AccessorToInt32(const AccessorIndex: Integer; const Field: TMFLong; const ForVertex: Boolean);
  var
    Accessor: TPasGLTF.TAccessor;
    A: TPasGLTFInt32DynamicArray;
    Len: Integer;
  begin
    Accessor := GetAccessor(AccessorIndex);
    if Accessor <> nil then
    begin
      A := Accessor.DecodeAsInt32Array(ForVertex);
      Len := Length(A);
      Field.Count := Len;
      if Len <> 0 then
        Move(A[0], Field.Items.L[0], SizeOf(Int32) * Len);
    end;
  end;

  procedure AccessorToFloat(const AccessorIndex: Integer; const Field: TMFFloat; const ForVertex: Boolean);
  var
    Accessor: TPasGLTF.TAccessor;
    A: TPasGLTFFloatDynamicArray;
    Len: Integer;
  begin
    Accessor := GetAccessor(AccessorIndex);
    if Accessor <> nil then
    begin
      A := Accessor.DecodeAsFloatArray(ForVertex);
      Len := Length(A);
      Field.Count := Len;
      if Len <> 0 then
        // Both glTF and X3D call it "Float", it is "Single" in Pascal
        Move(A[0], Field.Items.L[0], SizeOf(Single) * Len);
    end;
  end;

  procedure AccessorToVector2(const AccessorIndex: Integer; const Field: TMFVec2f; const ForVertex: Boolean);
  var
    Accessor: TPasGLTF.TAccessor;
    A: TPasGLTF.TVector2DynamicArray;
    Len: Integer;
  begin
    Accessor := GetAccessor(AccessorIndex);
    if Accessor <> nil then
    begin
      A := Accessor.DecodeAsVector2Array(ForVertex);
      Len := Length(A);
      Field.Count := Len;
      if Len <> 0 then
        Move(A[0], Field.Items.L[0], SizeOf(TVector2) * Len);
    end;
  end;

  procedure AccessorToVector3(const AccessorIndex: Integer; const Field: TMFVec3f; const ForVertex: Boolean);
  var
    Accessor: TPasGLTF.TAccessor;
    A: TPasGLTF.TVector3DynamicArray;
    Len: Integer;
  begin
    Accessor := GetAccessor(AccessorIndex);
    if Accessor <> nil then
    begin
      A := Accessor.DecodeAsVector3Array(ForVertex);
      Len := Length(A);
      Field.Count := Len;
      if Len <> 0 then
        Move(A[0], Field.Items.L[0], SizeOf(TVector3) * Len);
    end;
  end;

  { Read min / maximum 3D bounds from 3D glTF accessor. }
  function AccessorVector3MinMax(const AccessorIndex: Integer; out BoundingBox: TBox3D): Boolean;
  var
    Accessor: TPasGLTF.TAccessor;
  begin
    Result := false; // assume failure
    Accessor := GetAccessor(AccessorIndex);
    if Accessor <> nil then
    begin
      if (Accessor.MinArray.Count = 3) and
         (Accessor.MaxArray.Count = 3) then
      begin
        BoundingBox.Data[0] := Vector3(Accessor.MinArray[0], Accessor.MinArray[1], Accessor.MinArray[2]);
        BoundingBox.Data[1] := Vector3(Accessor.MaxArray[0], Accessor.MaxArray[1], Accessor.MaxArray[2]);
        //WritelnLog('AccessorVector3MinMax: %s', [BoundingBox.ToString]);
        Result := true;
      end else
      begin
        // perform correctness checks on Min/MaxArray
        if (Accessor.MinArray.Count <> 0) and (Accessor.MinArray.Count <> 3) then
          WritelnWarning('glTF', 'Accessor.MinArray has unexpected length %d, expected 0 or 3', [Accessor.MinArray.Count]);
        if (Accessor.MaxArray.Count <> 0) and (Accessor.MaxArray.Count <> 3) then
          WritelnWarning('glTF', 'Accessor.MaxArray has unexpected length %d, expected 0 or 3', [Accessor.MaxArray.Count]);
      end;
    end;
  end;

  procedure AccessorToVector4(const AccessorIndex: Integer; const Field: TVector4List;
    const ForVertex: Boolean); overload;
  var
    Accessor: TPasGLTF.TAccessor;
    A: TPasGLTF.TVector4DynamicArray;
    Len: Integer;
  begin
    Accessor := GetAccessor(AccessorIndex);
    if Accessor <> nil then
    begin
      A := Accessor.DecodeAsVector4Array(ForVertex);
      Len := Length(A);
      Field.Count := Len;
      if Len <> 0 then
        Move(A[0], Field.L[0], SizeOf(TVector4) * Len);
    end;
  end;

  procedure AccessorToVector4(const AccessorIndex: Integer; const Field: TMFVec4f;
    const ForVertex: Boolean); overload;
  begin
    AccessorToVector4(AccessorIndex, Field.Items, ForVertex);
  end;

  { Read 4D integer vector sequence (e.g. 4 joints indexes per vertex)
    from glTF into TInt32List.

    Note: It would be cleaner to read AccessorToVector4Integer to TVector4IntegerList,
    but X3D doesn't have MFVec4Int or such.
    So we read to TInt32List. }
  procedure AccessorToVector4Integer(const AccessorIndex: Integer; const Field: TInt32List; const ForVertex: Boolean);
  var
    Accessor: TPasGLTF.TAccessor;
    A: TPasGLTF.TInt32Vector4DynamicArray;
    Len: Integer;
  begin
    Accessor := GetAccessor(AccessorIndex);
    if Accessor <> nil then
    begin
      A := Accessor.DecodeAsInt32Vector4Array(ForVertex);
      Len := Length(A);
      Field.Count := Len * 4;
      if Len <> 0 then
        Move(A[0], Field.L[0], SizeOf(TVector4Integer) * Len);
    end;
  end;

  { unused now
  procedure AccessorToMatrix4(const AccessorIndex: Integer; const List: TMatrix4List; const ForVertex: Boolean);
  var
    Accessor: TPasGLTF.TAccessor;
    A: TPasGLTF.TMatrix4x4DynamicArray;
    Len: Integer;
  begin
    Accessor := GetAccessor(AccessorIndex);
    if Accessor <> nil then
    begin
      A := Accessor.DecodeAsMatrix4x4Array(ForVertex);
      Len := Length(A);
      List.Count := Len;
      if Len <> 0 then
        Move(A[0], List.L[0], SizeOf(TMatrix4) * Len);
    end;
  end;
  }

  procedure AccessorToRotation(const AccessorIndex: Integer; const Field: TMFRotation; const ForVertex: Boolean;
    const ReturnQuaternions: Boolean);
  var
    Accessor: TPasGLTF.TAccessor;
    A: TPasGLTF.TVector4DynamicArray;
    Len, I: Integer;
  begin
    Accessor := GetAccessor(AccessorIndex);
    if Accessor <> nil then
    begin
      A := Accessor.DecodeAsVector4Array(ForVertex);
      Len := Length(A);
      Field.Count := Len;
      if ReturnQuaternions then
      begin
        { Return exact quaternions, without converting to axis-angle.
          This will cooperate with TOrientationInterpolatorNode.KeyValueQuaternions. }
        for I := 0 to Len - 1 do
          Field.Items.L[I] := Vector4FromGltf(A[I]);
      end else
      begin
        // convert glTF rotation to X3D
        for I := 0 to Len - 1 do
          Field.Items.L[I] := RotationFromGltf(A[I]);
      end;
    end;
  end;

  { Set SingleTexCoord as a texture coordinate.
    Sets up TexCoordField as a TMultiTextureCoordinateNode instance,
    in case we have multiple texture coordinates. }
  procedure SetMultiTextureCoordinate(const Geometry: TAbstractGeometryNode;
    const SingleTexCoord: TTextureCoordinateNode);
  var
    TexCoordField: TSFNode;
    MultiTexCoord: TMultiTextureCoordinateNode;
  begin
    TexCoordField := Geometry.TexCoordField;

    if TexCoordField.Value <> nil then
      { only this procedure modifies this field,
        so it has to be TMultiTextureCoordinateNode if assigned. }
      MultiTexCoord := TexCoordField.Value as TMultiTextureCoordinateNode
    else
    begin
      MultiTexCoord := TMultiTextureCoordinateNode.Create;
      TexCoordField.Value := MultiTexCoord;
    end;

    if Geometry.FindTextureMapping(SingleTexCoord.Mapping, false) <> nil then
      WritelnWarning('Texture coordinate "%s" specified multiple times for the same glTF mesh', [
        SingleTexCoord.Mapping
      ]);

    MultiTexCoord.FdTexCoord.Add(SingleTexCoord);
  end;

  procedure FlipTextureCoordinates(const TexCoord: TVector2SingleList);
  var
    I: Integer;
  begin
    for I := 0 to TexCoord.Count - 1 do
      TexCoord.L[I].Y := 1  - TexCoord.L[I].Y;
  end;

  function PossiblyLitGeometry(const Geometry: TAbstractGeometryNode): Boolean;
  begin
    Result := not (
      (Geometry is TPointSetNode) or
      (Geometry is TIndexedLineSetNode) or
      (Geometry is TLineSetNode)
    );
  end;

  procedure ReadPrimitive(const Primitive: TPasGLTF.TMesh.TPrimitive;
    const ParentGroup: TGroupNode);
  var
    AttributeName: TPasGLTFUTF8String;
    Shape: TShapeNode;
    Geometry: TAbstractGeometryNode;
    Coord: TCoordinateNode;
    TexCoord: TTextureCoordinateNode;
    Normal: TNormalNode;
    Tangent: TTangentNode;
    Color: TColorNode;
    ColorRGBA: TColorRGBANode;
    ColorAccessor: TPasGLTF.TAccessor;
    IndexField: TMFLong;
    Appearance: TGltfAppearanceNode;
    MetadataCollision: String;
    Weights: TVector4List;
    Joints: TInt32List;
    ShapeBBox: TBox3D;
  begin
    // create X3D geometry and shape nodes
    if Primitive.Indices <> -1 then
    begin
      case Primitive.Mode of
        // TODO: We don't have indexed points in X3D.
        TPasGLTF.TMesh.TPrimitive.TMode.Points       : Geometry := TPointSetNode.CreateWithShape(Shape);
        TPasGLTF.TMesh.TPrimitive.TMode.Lines        :
          begin
            Geometry := TIndexedLineSetNode.CreateWithShape(Shape);
            TIndexedLineSetNode(Geometry).Mode := lmPair;
          end;
        TPasGLTF.TMesh.TPrimitive.TMode.LineLoop     :
          begin
            Geometry := TIndexedLineSetNode.CreateWithShape(Shape);
            TIndexedLineSetNode(Geometry).Mode := lmLoop;
          end;
        TPasGLTF.TMesh.TPrimitive.TMode.LineStrip    : Geometry := TIndexedLineSetNode.CreateWithShape(Shape);
        TPasGLTF.TMesh.TPrimitive.TMode.Triangles    : Geometry := TIndexedTriangleSetNode.CreateWithShape(Shape);
        TPasGLTF.TMesh.TPrimitive.TMode.TriangleStrip: Geometry := TIndexedTriangleStripSetNode.CreateWithShape(Shape);
        TPasGLTF.TMesh.TPrimitive.TMode.TriangleFan  : Geometry := TIndexedTriangleFanSetNode.CreateWithShape(Shape);
        else
          begin
            WritelnWarning('glTF', 'Primitive mode not implemented (in indexed mode): ' + PrimitiveModeToStr(Primitive.Mode));
            Exit;
          end;
      end;
    end else
    begin
      case Primitive.Mode of
        TPasGLTF.TMesh.TPrimitive.TMode.Points       : Geometry := TPointSetNode.CreateWithShape(Shape);
        TPasGLTF.TMesh.TPrimitive.TMode.Lines        :
          begin
            Geometry := TLineSetNode.CreateWithShape(Shape);
            TLineSetNode(Geometry).Mode := lmPair;
          end;
        TPasGLTF.TMesh.TPrimitive.TMode.LineLoop     :
          begin
            Geometry := TLineSetNode.CreateWithShape(Shape);
            TLineSetNode(Geometry).Mode := lmLoop;
          end;
        TPasGLTF.TMesh.TPrimitive.TMode.LineStrip    : Geometry := TLineSetNode.CreateWithShape(Shape);
        TPasGLTF.TMesh.TPrimitive.TMode.Triangles    : Geometry := TTriangleSetNode.CreateWithShape(Shape);
        TPasGLTF.TMesh.TPrimitive.TMode.TriangleStrip: Geometry := TTriangleStripSetNode.CreateWithShape(Shape);
        TPasGLTF.TMesh.TPrimitive.TMode.TriangleFan  : Geometry := TTriangleFanSetNode.CreateWithShape(Shape);
        else
          begin
            WritelnWarning('glTF', 'Primitive mode not implemented (in non-indexed) mode: ' + PrimitiveModeToStr(Primitive.Mode));
            Exit;
          end;
      end;
    end;

    Appearance := nil; // may be used in "except" clause, so make sure it is defined

    try
      { We need to name shape nodes, to later have unique names for interpolators. }
      Shape.X3DName :=
        { mesh name } ParentGroup.X3DName +
        { primitive index } '_Primitive' + IntToStr(ParentGroup.FdChildren.Count);

      // read indexes
      IndexField := Geometry.CoordIndexField;
      if IndexField <> nil then
      begin
        Assert(Primitive.Indices <> -1);
        AccessorToInt32(Primitive.Indices, IndexField, false);
      end;

      // parse attributes (initializing Coord, TexCoord and other such nodes)
      // TODO: ForVertex true for all, or just for POSITION?
      for AttributeName in Primitive.Attributes.Keys do
      begin
        if (AttributeName = 'POSITION') and (Geometry.CoordField <> nil) then
        begin
          Coord := TCoordinateNode.Create;
          AccessorToVector3(Primitive.Attributes[AttributeName], Coord.FdPoint, true);
          Geometry.CoordField.Value := Coord;
          // to speedup reading, use bbox from the accessor, if available
          if not AccessorVector3MinMax(Primitive.Attributes[AttributeName], ShapeBBox) then
            ShapeBBox := TBox3D.FromPoints(Coord.FdPoint.Items);
          Shape.BBox := ShapeBBox;
          { Do special fix for line strip and line loop: glTF specifies just one strip/loop,
            put it in VertexCount. }
          if (Geometry is TLineSetNode) and
            (TLineSetNode(Geometry).Mode in [lmStrip, lmLoop]) then
            TLineSetNode(Geometry).SetVertexCount([Coord.FdPoint.Count]);
        end else
        if IsPrefix('TEXCOORD_', AttributeName, false) and (Geometry.TexCoordField <> nil) then
        begin
          TexCoord := TTextureCoordinateNode.Create;
          TexCoord.Mapping := AttributeName;
          AccessorToVector2(Primitive.Attributes[AttributeName], TexCoord.FdPoint, false);
          { We prefer to flip the texture, using TImageTextureNode.FlipVertically,
            and not make a (slower) flipping of texture coordinates.
            But when CastleX3dExtensions = false, we have no other choice right now but to flip them. }
          if not CastleX3dExtensions then
            FlipTextureCoordinates(TexCoord.FdPoint.Items);
          SetMultiTextureCoordinate(Geometry, TexCoord);
        end else
        if (AttributeName = 'NORMAL') and (Geometry is TAbstractComposedGeometryNode) then
        begin
          Normal := TNormalNode.Create;
          AccessorToVector3(Primitive.Attributes[AttributeName], Normal.FdVector, false);
          TAbstractComposedGeometryNode(Geometry).FdNormal.Value := Normal;
        end else
        if (AttributeName = 'COLOR_0') and (Geometry.ColorField <> nil) then
        begin
          ColorAccessor := GetAccessor(Primitive.Attributes[AttributeName]);
          if ColorAccessor.Type_ = TPasGLTF.TAccessor.TType.Vec4 then
          begin
            ColorRGBA := TColorRGBANode.Create;
            ColorRGBA.Mode := cmModulate;
            AccessorToVector4(Primitive.Attributes[AttributeName], ColorRGBA.FdColor, false);
            Geometry.ColorField.Value := ColorRGBA;
          end else
          begin
            Color := TColorNode.Create;
            Color.Mode := cmModulate;
            AccessorToVector3(Primitive.Attributes[AttributeName], Color.FdColor, false);
            Geometry.ColorField.Value := Color;
          end;
        end else
        if (AttributeName = 'TANGENT') and (Geometry is TAbstractComposedGeometryNode) then
        begin
          Tangent := TTangentNode.Create;
          AccessorToVector4(Primitive.Attributes[AttributeName], Tangent.FdVector, false);
          TAbstractComposedGeometryNode(Geometry).FdTangent.Value := Tangent;
        end else
        if (AttributeName = 'JOINTS_0') then
        begin
          if Geometry.SkinWeightsJoints(Weights, Joints) then
            AccessorToVector4Integer(Primitive.Attributes[AttributeName], Joints, false)
          else
            WritelnWarning('glTF provided joints information, but skinned animation not possible on node %s', [
              Geometry.NiceName
            ]);
        end else
        if (AttributeName = 'WEIGHTS_0') then
        begin
          if Geometry.SkinWeightsJoints(Weights, Joints) then
            AccessorToVector4(Primitive.Attributes[AttributeName], Weights, false)
          else
            WritelnWarning('glTF provided weights information, but skinned animation not possible on node %s', [
              Geometry.NiceName
            ]);
        end else
          WritelnLog('glTF', 'Ignoring vertex attribute ' + AttributeName + ', not implemented (for this primitive mode)');
      end;

      // determine Appearance
      if Between(Primitive.Material, 0, Appearances.Count - 1) then
        Appearance := Appearances[Primitive.Material] as TGltfAppearanceNode
      else
      begin
        Appearance := DefaultAppearance;
        if Primitive.Material <> -1 then
          WritelnWarning('glTF', 'Primitive specifies invalid material index %d',
            [Primitive.Material]);
      end;
      Appearance.Used := true;
      Appearance.UsedAsLit := Appearance.UsedAsLit or PossiblyLitGeometry(Geometry);
      Shape.Appearance := Appearance;

      // apply additional TGltfAppearanceNode parameters, specified in X3D at geometry
      Geometry.Solid := not Appearance.DoubleSided;

      if CastleX3dExtensions then
        Shape.GenerateTangents;

      MetadataCollision := ParentGroup.MetadataString['CastleCollision'];
      if MetadataCollision = 'none' then
        Shape.Collision := scNone
      else
      if MetadataCollision = 'box' then
        Shape.Collision := scBox
      else
      if (MetadataCollision = '') or (MetadataCollision = 'default') then
        Shape.Collision := scDefault
      else
        WritelnWarning('Invalid value for "CastleCollision" custom property, ignoring: %s', [MetadataCollision]);

    except
      { Free Shape, to not leak memory in case e.g. GenerateTangents
        raises exception.
        Protect Shape.Appearance from being freed, as it's shared in Appearances
        array. }
      if Appearance <> nil then
        Appearance.KeepExistingBegin;
      FreeAndNil(Shape);
      if Appearance <> nil then
        Appearance.KeepExistingEnd;
      raise;
    end;

    // add to X3D
    ParentGroup.AddChildren(Shape);
    ReadMetadata(Primitive.Extras, Shape);
  end;

  procedure ReadMesh(const Mesh: TPasGLTF.TMesh;
    const ParentGroup: TAbstractGroupingNode); overload;
  var
    Primitive: TPasGLTF.TMesh.TPrimitive;
    Group: TGroupNode;
    I: Integer;
  begin
    Group := TGroupNode.Create;
    Group.X3DName := Mesh.Name;
    { Assign name to more easily recognize this in X3D output,
      and to have unique names for TShapeNode,
      which implies unique names for animations.
      Testcase: Quaternius monster glTF models,
      https://quaternius.com/packs/ultimatemonsters.html ,
      convert Bunny.gltf to X3D.
      Should not make any warning. }
    if Group.X3DName = '' then
      Group.X3DName := 'Mesh' + IntToStr(ParentGroup.FdChildren.Count);

    ParentGroup.AddChildren(Group);
    ExportNodes.Add(Group);

    ReadMetadata(Mesh.Extras, Group);

    for I := 0 to Mesh.Primitives.Count - 1 do
    begin
      Primitive := Mesh.Primitives[I];
      ReadPrimitive(Primitive, Group);
    end;
  end;

  procedure ReadMesh(const MeshIndex: Integer;
    const ParentGroup: TAbstractGroupingNode); overload;
  begin
    if Between(MeshIndex, 0, Document.Meshes.Count - 1) then
      ReadMesh(Document.Meshes[MeshIndex], ParentGroup)
    else
      WritelnWarning('glTF', 'Mesh index invalid: %d', [MeshIndex]);
  end;

  procedure ReadCamera(const Camera: TPasGLTF.TCamera;
    const ParentGroup: TAbstractGroupingNode); overload;
  var
    OrthoViewpoint: TOrthoViewpointNode;
    Viewpoint: TViewpointNode;
  begin
    if Camera.Type_ = TPasGLTF.TCamera.TCameraType.Orthographic then
    begin
      OrthoViewpoint := TOrthoViewpointNode.Create;
      OrthoViewpoint.X3DName := Camera.Name;
      OrthoViewpoint.Position := TVector3.Zero;
      if CastleX3dExtensions then
      begin
        OrthoViewpoint.AutoCenterOfRotation := true;
        OrthoViewpoint.GravityTransform := false;
      end;
      ParentGroup.AddChildren(OrthoViewpoint);

      ReadMetadata(Camera.Extras, OrthoViewpoint);

      ExportNodes.Add(OrthoViewpoint);
    end else
    begin
      Viewpoint := TViewpointNode.Create;
      Viewpoint.X3DName := Camera.Name;
      Viewpoint.Position := TVector3.Zero;
      if Camera.Perspective.YFov <> 0 then
        Viewpoint.FieldOfView := Camera.Perspective.YFov;
      if CastleX3dExtensions then
      begin
        Viewpoint.AutoCenterOfRotation := true;
        Viewpoint.GravityTransform := false;
      end;
      ParentGroup.AddChildren(Viewpoint);

      ReadMetadata(Camera.Extras, Viewpoint);

      ExportNodes.Add(Viewpoint);
    end;
  end;

  procedure ReadCamera(const CameraIndex: Integer;
    const ParentGroup: TAbstractGroupingNode); overload;
  begin
    if Between(CameraIndex, 0, Document.Cameras.Count - 1) then
      ReadCamera(Document.Cameras[CameraIndex], ParentGroup)
    else
      WritelnWarning('glTF', 'Camera index invalid: %d', [CameraIndex]);
  end;

  procedure ReadNode(const NodeIndex: Integer; const ParentGroup: TAbstractGroupingNode);
  var
    Transform: TTransformNode;

    { Apply Node.Skin, adding a new item to SkinsToInitialize list
      and making the node collide as a box (otherwise every frame we would recalculate octree). }
    procedure ApplySkin(const Skin: TPasGLTF.TSkin);
    var
      SkinToInitialize, SkinToAddShapes: TSkinToInitialize;
      ParentOfShapes: TAbstractGroupingNode;
    begin
      { Look for existing Skin in SkinsToInitialize first,
        in case the same Skin is used by multiple nodes.
        Testcases:
        - Bunny.gltf in data/ of tests/, both Bunny and Carrot meshes refer to same skin.
        - Naxiah from Seeds. }
      if not SkinsToInitialize.TryGetValue(Skin, SkinToInitialize) then
      begin
        SkinToInitialize := TSkinToInitialize.Create;
        SkinToInitialize.GltfSkin := Skin;
        SkinToInitialize.InitializeInverseBindMatrices(Document);
        SkinToInitialize.InitializeCanonical(SkinsToInitialize);
        SkinsToInitialize.Add(Skin, SkinToInitialize);
      end;

      // use TSkinToInitialize.Canonical, to add shapes into one skin
      SkinToAddShapes := SkinToInitialize;
      if SkinToAddShapes.Canonical <> nil then
        SkinToAddShapes := SkinToInitialize.Canonical;

      // ParentOfShapes is the group created inside ReadMesh
      ParentOfShapes := Transform.FdChildren.InternalItems.Last as TAbstractGroupingNode;
      SkinToAddShapes.ParentsOfShapes.Add(ParentOfShapes);
    end;

    { Process glTF extensions for TPasGLTF.TNode.
      Right now: just KHR_node_visibility. }
    procedure ReadNodeExtensions(const Node: TPasGLTF.TNode; const Transform: TTransformNode);
    var
      JsonVisibilityItem: TPasJSONItem;
      JsonVisibilityObject: TPasJSONItemObject;
    begin
      if Node.Extensions is TPasJSONItemObject then
      begin
        JsonVisibilityItem := TPasJSONItemObject(Node.Extensions).Properties['KHR_node_visibility'];
        if JsonVisibilityItem is TPasJSONItemObject then
        begin
          JsonVisibilityObject := TPasJSONItemObject(JsonVisibilityItem);
          if JsonVisibilityObject.Properties['visible'] is TPasJSONItemBoolean then
          begin
            Transform.Visible := TPasJSONItemBoolean(JsonVisibilityObject.Properties['visible']).Value;
          end;
        end;
      end;
    end;

  var
    Node: TPasGLTF.TNode;
    NodeMatrix: TMatrix4;
    Translation, Scale: TVector3;
    Rotation: TVector4;
    ChildNodeIndex: Integer;
  begin
    if Between(NodeIndex, 0, Document.Nodes.Count - 1) then
    begin
      Node := Document.Nodes[NodeIndex];
      NodeMatrix := Matrix4FromGltf(Node.Matrix);

      if not TMatrix4.PerfectlyEquals(NodeMatrix, TMatrix4.Identity) then
      begin
        MatrixDecompose(NodeMatrix, Translation, Rotation, Scale);
      end else
      begin
        Translation := Vector3FromGltf(Node.Translation);
        Rotation := RotationFromGltf(Node.Rotation);
        Scale := Vector3FromGltf(Node.Scale);
      end;

      Transform := TTransformNode.Create;
      Transform.X3DName := Node.Name;
      { Assign name to more easily recognize this in X3D output. }
      if Transform.X3DName = '' then
        Transform.X3DName := 'Node' + IntToStr(NodeIndex);
      Transform.Translation := Translation;
      Transform.Rotation := Rotation;
      Transform.Scale := Scale;
      ParentGroup.AddChildren(Transform);

      ReadMetadata(Node.Extras, Transform);

      if Node.Mesh <> -1 then
      begin
        ReadMesh(Node.Mesh, Transform);

        if Node.Skin <> -1 then
        begin
          if Between(Node.Skin, 0, Document.Skins.Count - 1) then
            ApplySkin(Document.Skins[Node.Skin])
          else
            WritelnWarning('glTF', 'Skin index invalid: %d', [Node.Skin]);
        end;
      end;

      if Node.Camera <> -1 then
        ReadCamera(Node.Camera, Transform);

      Lights.ReadNode(Node, Transform);

      ReadNodeExtensions(Node, Transform);

      for ChildNodeIndex in Node.Children do
        ReadNode(ChildNodeIndex, Transform);

      // add to Nodes list
      Nodes.Count := Max(Nodes.Count, NodeIndex + 1);
      if Nodes[NodeIndex] <> nil then
        WritelnWarning('glTF', 'Node %d read multiple times (impossible if glTF is a strict tree)', [NodeIndex])
      else
        Nodes[NodeIndex] := Transform;
    end else
      WritelnWarning('glTF', 'Node index invalid: %d', [NodeIndex]);
  end;

  procedure ReadScene(const SceneIndex: Integer; const ParentGroup: TAbstractGroupingNode);
  var
    NodeIndex: Integer;
  begin
    if Between(SceneIndex, 0, Document.Scenes.Count - 1) then
    begin
      SceneGltf := Document.Scenes[SceneIndex];
      for NodeIndex in SceneGltf.Nodes do
        ReadNode(NodeIndex, ParentGroup);
    end else
      WritelnWarning('glTF', 'Scene index invalid: %d', [SceneIndex]);
  end;

  function ReadSampler(const Sampler: TPasGLTF.TAnimation.TSampler;
    const Node: TTransformNode;
    const Path: TGltfSamplerPath;
    const TimeSensor: TTimeSensorNode;
    const ParentGroup: TAbstractGroupingNode;
    out Duration: TFloatTime): TAbstractInterpolatorNode;
  var
    InterpolatePosition: TPositionInterpolatorNode;
    InterpolateOrientation: TOrientationInterpolatorNode;
    Interpolator: TAbstractInterpolatorNode;
    InterpolatorOutputEvent: TX3DEvent;
    TargetField: TX3DField;
    I: Integer;
  begin
    // silence Delphi warnings
    InterpolatePosition := nil;
    InterpolateOrientation := nil;

    case Path of
      gsTranslation, gsScale:
        begin
          InterpolatePosition := TPositionInterpolatorNode.Create;
          Interpolator := InterpolatePosition;
          InterpolatorOutputEvent := InterpolatePosition.EventValue_changed;
          AccessorToVector3(Sampler.Output, InterpolatePosition.FdKeyValue, false);
          case Path of
            gsTranslation: TargetField := Node.FdTranslation;
            gsScale      : TargetField := Node.FdScale;
            else raise EInternalError.Create('ReadSampler vector3 - Path?');
          end;
        end;
      gsRotation:
        begin
          InterpolateOrientation := TOrientationInterpolatorNode.Create;
          Interpolator := InterpolateOrientation;
          InterpolatorOutputEvent := InterpolateOrientation.EventValue_changed;
          AccessorToRotation(Sampler.Output, InterpolateOrientation.FdKeyValue, false, CastleX3dExtensions);
          InterpolateOrientation.KeyValueQuaternions := CastleX3dExtensions;
          TargetField := Node.FdRotation;
        end;
      {$ifndef COMPILER_CASE_ANALYSIS}
      else raise EInternalError.Create('ReadSampler - Path?');
      {$endif}
    end;

    { Put both Node.X3DName and TargetField.X3DName into Interpolator.X3DName.
      We create new interpolator for each target node (Transform) and field
      (like translation, rotation...) so we want to generate unique names for them
      (if animation names in glTF were unique). }
    Interpolator.X3DName := 'Animate_' + TimeSensor.X3DName + '_' + Node.X3DName + '_' + TargetField.X3DName;

    AccessorToFloat(Sampler.Input, Interpolator.FdKey, false);
    if Interpolator.FdKey.Count <> 0 then
      Duration := Interpolator.FdKey.Items.Last
    else
      Duration := 0;

    ParentGroup.AddChildren(Interpolator);

    ParentGroup.AddRoute(TimeSensor.EventFraction_changed, Interpolator.EventSet_fraction);
    ParentGroup.AddRoute(InterpolatorOutputEvent, TargetField);

    Result := Interpolator;

    // take into account Interpolation
    case Sampler.Interpolation of
      TPasGLTF.TAnimation.TSampler.TSamplerType.Linear: ; // nothing to do
      TPasGLTF.TAnimation.TSampler.TSamplerType.Step:
        Interpolator.Interpolation := inStep;
      TPasGLTF.TAnimation.TSampler.TSamplerType.CubicSpline:
        begin
          // May spam too much. Assume that our current approximation is good enough.
          // WritelnWarning('Animation interpolation "CubicSpline" not supported yet, approximating by "Linear"');
          case Path of
            gsTranslation, gsScale:
              begin
                if InterpolatePosition.FdKeyValue.Count <>
                   InterpolatePosition.FdKey.Count * 3 then
                begin
                  WritelnWarning('For "CubicSpline", expected 3 output values for each input time, got %d for %d', [
                    InterpolatePosition.FdKeyValue.Count,
                    InterpolatePosition.FdKey.Count
                  ]);
                  Exit;
                end;
                for I := 0 to InterpolatePosition.FdKeyValue.Count div 3 - 1 do
                  InterpolatePosition.FdKeyValue.Items[I] :=
                    InterpolatePosition.FdKeyValue.Items[3 * I + 1];
                InterpolatePosition.FdKeyValue.Count := InterpolatePosition.FdKeyValue.Count div 3;
              end;
            gsRotation:
              begin
                if InterpolateOrientation.FdKeyValue.Count <>
                   InterpolateOrientation.FdKey.Count * 3 then
                begin
                  WritelnWarning('For "CubicSpline", expected 3 output values for each input time, got %d for %d', [
                    InterpolateOrientation.FdKeyValue.Count,
                    InterpolateOrientation.FdKey.Count
                  ]);
                  Exit;
                end;
                for I := 0 to InterpolateOrientation.FdKeyValue.Count div 3 - 1 do
                  InterpolateOrientation.FdKeyValue.Items[I] :=
                    InterpolateOrientation.FdKeyValue.Items[3 * I + 1];
                InterpolateOrientation.FdKeyValue.Count := InterpolateOrientation.FdKeyValue.Count div 3;
              end;
            {$ifndef COMPILER_CASE_ANALYSIS}
            else raise EInternalError.Create('ReadSampler - Path?');
            {$endif}
          end;
        end;
      {$ifndef COMPILER_CASE_ANALYSIS}
      else
        begin
          WritelnWarning('Given animation interpolation is not supported');
        end;
      {$endif}
    end;
  end;

  procedure ReadAnimation(const Animation: TPasGLTF.TAnimation; const ParentGroup: TAbstractGroupingNode);
  var
    TimeSensor: TTimeSensorNode;
    Channel: TPasGLTF.TAnimation.TChannel;
    Sampler: TPasGLTF.TAnimation.TSampler;
    Node: TTransformNode;
    Duration, MaxDuration: TFloatTime;
    Interpolator: TAbstractInterpolatorNode;
    NodeIndex, I: Integer;
    Anim: TAnimation;
    InterpolatorRec: TInterpolator;
    Path: TGltfSamplerPath;
  begin
    Anim := TAnimation.Create;
    Animations.Add(Anim);

    TimeSensor := TTimeSensorNode.Create;
    if Animation.Name = '' then
      { Needs a name, otherwise TCastleSceneCore.AnimationsList would ignore it. }
      TimeSensor.X3DName := 'unnamed'
    else
      TimeSensor.X3DName := Animation.Name;
    ParentGroup.AddChildren(TimeSensor);
    Anim.TimeSensor := TimeSensor;

    MaxDuration := 0;
    for Channel in Animation.Channels do
    begin
      NodeIndex := Channel.Target.Node;

      // glTF spec says "When node isn't defined, channel should be ignored"
      if NodeIndex = -1 then
        Continue;

      if not (Between(NodeIndex, 0, Nodes.Count - 1) and (Nodes[NodeIndex] <> nil)) then
      begin
        WritelnWarning('Node index %d indicated by animation %s was not imported', [
          NodeIndex,
          TimeSensor.X3DName
        ]);
        Continue;
      end;

      Node := Nodes[NodeIndex] as TTransformNode;

      // read Sampler
      if not Between(Channel.Sampler, 0, Animation.Samplers.Count - 1) then
      begin
        WritelnWarning('Invalid animation "%s" sampler index %d', [
          TimeSensor.X3DName,
          Channel.Sampler
        ]);
        Continue;
      end;

      Sampler := Animation.Samplers[Channel.Sampler];

      // read channel Path
      if Channel.Target.Path = 'translation' then
        Path := gsTranslation
      else
      if Channel.Target.Path = 'rotation' then
        Path := gsRotation
      else
      if Channel.Target.Path = 'scale' then
        Path := gsScale
      else
      begin
        WritelnWarning('Animating "%s" not supported', [Channel.Target.Path]);
        Continue;
      end;

      // call ReadSampler with all information
      Interpolator := ReadSampler(Sampler, Node, Path, TimeSensor, ParentGroup, Duration);

      // extend Anim.Interpolators list
      InterpolatorRec.Node := Interpolator;
      InterpolatorRec.Target := Node;
      InterpolatorRec.Path := Path;
      Anim.Interpolators.Add(InterpolatorRec);

      MaxDuration := Max(MaxDuration, Duration);
    end;

    // adjust TimeSensor duration, scale the keys in all Interpolators to be in 0..1 range
    if MaxDuration <> 0 then
    begin
      TimeSensor.CycleInterval := MaxDuration;
      for I := 0 to Anim.Interpolators.Count - 1 do
      begin
        Interpolator := Anim.Interpolators[I].Node;
        Interpolator.FdKey.Items.MultiplyAll(1 / MaxDuration);
      end;
    end;
  end;

  { Place the Skin node in the X3D nodes Transform hierarchy
    where the Skin.Skeleton is right now.
    You have to call this exactly once, because after this --
    Skin.Skeleton will not be in any X3D nodes Transform hierarchy,
    it will be only inside Skin node.

    The Skin node (actually similar to HAnimHumanoid) is expected
    to be in the place of X3D hierarchy where the skeleton is. }
  procedure AddSkinToHierarchy(const Skin: TSkinNode);
  var
    ParentFieldsCopy: TX3DFieldList;
    ParentField: TX3DField;
    ParentNode: TX3DNode;
    ParentNodeGroup: TAbstractGroupingNode;
    IndexToReplace: Integer;
    I: Integer;
  begin
    Assert(Skin.Skeleton <> nil);
    ParentFieldsCopy := TX3DFieldList.Create(false);
    try
      // copy ParentFields -> ParentFieldsCopy
      // ParentFieldsCopy.AddRange(Skin.Skeleton.ParentFields); // not possible
      ParentFieldsCopy.Count := Skin.Skeleton.ParentFieldsCount;
      for I := 0 to ParentFieldsCopy.Count - 1 do
        ParentFieldsCopy[I] := Skin.Skeleton.ParentFields[I];

      for I := 0 to ParentFieldsCopy.Count - 1 do
      begin
        ParentField := ParentFieldsCopy[I];
        ParentNode := ParentField.ParentNode as TX3DNode;
        if ParentNode = nil then
        begin
          WritelnWarning('AddSkinToHierarchy found unexpected state, Skin.Skeleton has no parent. Submit a bug with glTF testcase.');
          Continue;
        end;

        if ParentNode is TAbstractGroupingNode then
        begin
          ParentNodeGroup := TAbstractGroupingNode(ParentNode);
          IndexToReplace := ParentNodeGroup.FdChildren.IndexOf(Skin.Skeleton);
          if IndexToReplace = -1 then
          begin
            WritelnWarning('AddSkinToHierarchy found unexpected state, Skin.Skeleton is not a child of its parent (%s). Submit a bug with glTF testcase.', [
              ParentNode.NiceName
            ]);
            Continue;
          end;

          { Note that this decreases the refcount of Skin.Skeleton,
            but it's not a problem (it will not be freed) because it's referenced
            by Skin. }
          ParentNodeGroup.FdChildren[IndexToReplace] := Skin;
        end else
        if not (ParentNode is TSkinNode) then
        begin
          WritelnWarning('AddSkinToHierarchy found unexpected state, Skin.Skeleton has a parent that is not TAbstractGroupingNode. Submit a bug with glTF testcase.');
          Continue;
        end else
        begin
          { We know now that ParentNode is TSkinNode (and <> nil).
            The "ParentNode <> Skin" would indicate that the skeleton is a
            root of more than one skin, which is not supported.
            We also check for it already in ReadSkin, so this should not happen. }
          Assert(ParentNode = Skin, 'Skeleton is affected by more than one skin, but we already checked+warned about this in ReadSkin');
        end;
      end;
    finally FreeAndNil(ParentFieldsCopy) end;
  end;

  (*
  { This is a hacky way to determine bounding box after skin animation
    is applied. We just enlarge the box in all dimensions by a proportional
    size that "seems to be good enough for testcases".
    We need this, as otherwise too-small bounding box could result in
    frustum culling hiding the object. See https://castle-engine.io/skin

    Should be unnecessary now that we have CalculateSkinnedShapesBoundingBoxes. }
  function EnlargeBoxForAnimation(const Box: TBox3D): TBox3D;
  var
    BoxIncrease: TVector3;
  begin
    Result := Box;
    if not Result.IsEmpty then
    begin
      BoxIncrease.X := Result.MaxSize / 2;
      BoxIncrease.Y := BoxIncrease.X;
      BoxIncrease.Z := BoxIncrease.X;
      Result.Data[0] := Result.Data[0] - BoxIncrease;
      Result.Data[1] := Result.Data[1] + BoxIncrease;
    end;
  end;
  *)

  { Add skin information (TSkinNode) based on TSkinToInitialize. }
  procedure ReadSkin(const Skin: TPasGLTF.TSkin;
    const SkinToInitialize: TSkinToInitialize);
  var
    SkinNode, PreviousSkinNode: TSkinNode;
    SkeletonRootIndex: Integer;
    I: Integer;
    ParentOfShapesUncasted: TX3DNode;
    ParentOfShapes: TAbstractGroupingNode;
    ShapeNode: TShapeNode;
    NewSkeleton: TAbstractGroupingNode;
  begin
    if SkinToInitialize.Canonical <> nil then
    begin
      { no need to process SkinToInitialize, as the canonical skin will
        be processed and has all the shapes. }
      Assert(SkinToInitialize.ParentsOfShapes.Count = 0);
      Exit;
    end;

    SkinNode := TSkinNode.Create(Skin.Name, BaseUrl);
    try

      // calculate SkinNode.Skeleton (root joint)
      SkeletonRootIndex := Skin.Skeleton;
      if SkeletonRootIndex = -1 then
        NewSkeleton := CurrentScene
      else
      begin
        if not Between(SkeletonRootIndex, 0, Nodes.Count - 1) then
        begin
          WritelnWarning('Skin "%s" specifies invalid skeleton root node index %d', [
            Skin.Name,
            SkeletonRootIndex
          ]);
          Exit;
        end;
        NewSkeleton := Nodes[SkeletonRootIndex] as TAbstractGroupingNode;
      end;

      { Check we don't have more than one skin referring to the same skeleton,
        as this is not supported. }
      PreviousSkinNode := HasParentSkin(NewSkeleton);
      if PreviousSkinNode <> nil then
      begin
        Assert(PreviousSkinNode <> SkinNode, 'Impossible for NewSkeleton to already refer to newly created SkinNode');
        WritelnWarning('glTF', 'Skeleton "%s" is a root of more than one skin (named: "%s" and "%s"). This is not supported (see KHR_skin_strict discussion).', [
          NewSkeleton.NiceName,
          PreviousSkinNode.X3DName,
          SkinNode.X3DName
        ]);
        { Do not continue, as we would then cause more problems:
          - we would move shapes affected by this skin node into our
            SkinNode.FdShapes, by below code:

              ...
              SkinNode.FdShapes.Add(ShapeNode);
              ParentOfShapes.FdChildren.Delete(I)

          - but our AddSkinToHierarchy for previous and new skin node conflict:
            they both want to replace NewSkeleton with their skin node
            in X3D hierarchy. Only one will remain, and the other SkinNode
            would be discarded.

          We're OK in this case to discard the new skin,
          but keep the shapes then (unanimated) in the place where they are.
        }
        Exit;
      end;

      SkinNode.Skeleton := NewSkeleton;

      AddSkinToHierarchy(SkinNode);

      // calculate SkinNode.Joints
      SkinNode.FdJoints.Count := Skin.Joints.Count;
      for I := 0 to Skin.Joints.Count - 1 do
      begin
        if not Between(Skin.Joints[I], 0, Nodes.Count - 1) then
        begin
          WritelnWarning('Skin "%s" specifies invalid joint index %d', [
            Skin.Name,
            Skin.Joints[I]
          ]);
          { Exit from ReadSkin, as we cannot continue.
            Joints indexes will make no sense if we omit some joint on the list. }
          Exit;
        end;
        SkinNode.FdJoints[I] := Nodes[Skin.Joints[I]];
      end;

      // calculate SkinNode.InverseBindMatrices
      SkinToInitialize.AssignToInverseBindMatrices(SkinNode.FdInverseBindMatrices.Items);

      if SkinNode.FdJoints.Count <>
        SkinNode.FdInverseBindMatrices.Count then
      begin
        WritelnWarning('Joints and InverseBindMatrices counts differ for skin "%s": %d and %d', [
          Skin.Name,
          SkinNode.FdJoints.Count,
          SkinNode.FdInverseBindMatrices.Count
        ]);
        Exit;
      end;

      // move shapes underneath SkinToInitialize.ParentsOfShapes to SkinNode.Shapes
      for ParentOfShapesUncasted in SkinToInitialize.ParentsOfShapes do
      begin
        ParentOfShapes := ParentOfShapesUncasted as TAbstractGroupingNode;
        I := 0;
        while I < ParentOfShapes.FdChildren.Count do
        begin
          if ParentOfShapes.FdChildren[I] is TShapeNode then
          begin
            ShapeNode := TShapeNode(ParentOfShapes.FdChildren[I]);

            { Make shapes collide as simple boxes.
              We don't want to recalculate octree of their triangles each frame,
              and their boxes are easy, since we fill shape's bbox. }
            ShapeNode.Collision := scBox;

            //ShapeNode.BBox := EnlargeBoxForAnimation(ShapeNode.BBox);

            { To satisfy glTF requirements
              """
              Client implementations should apply only the transform of the skeleton root
              node to the skinned mesh while ignoring the transform of the skinned mesh node.
              """
              (later rephrased in glTF as
              """
              Only the joint transforms are applied to the skinned mesh;
              the transform of the skinned mesh node MUST be ignored.
              """

              Solution: Just reparent the meshes under TSkinNode.

              Testcase:
              https://github.com/castle-engine/demo-models/blob/master/animation/blender_skinned_animation/skinned_anim.glb . }
            SkinNode.FdShapes.Add(ShapeNode);
            ParentOfShapes.FdChildren.Delete(I);
          end else
            Inc(I);
        end;
      end;

      CalculateSkinnedShapesBoundingBoxes(SkinNode, Animations, Nodes,
        Skin.Joints, Document.Nodes, SceneGltf.Nodes, SkeletonRootIndex,
        { Place the trigger nodes in the root of X3D file.
          This allows to save the ROUTEs properly,
          as they must be saved after the corresponding nodes.
          Testcase: save from glTF to X3D quaternius/Bunny.gltf,
          auto-tested by TTestX3DNodes.TestGltfConversion. }
        Result);
    finally
      // If we Exit above prematurely, because some check fails,
      // SkinNode may remain initialized but unused.
      FreeIfUnusedAndNil(SkinNode);
    end;
  end;

  { Finalize reading glTF skins.
    Must be called after Nodes and SkinsToInitialize are ready, so after ReadNodes. }
  procedure ReadSkins;
  var
    SkinToInitializePair: {$ifdef FPC} TSkinToInitializeList.TDictionaryPair {$else} TPair<TPasGLTF.TSkin, TSkinToInitialize> {$endif};
  begin
    for SkinToInitializePair in SkinsToInitialize do
      ReadSkin(SkinToInitializePair.Key, SkinToInitializePair.Value);
  end;

  { EXPORT nodes, so that using glTF animations in X3D is possible, like on
    https://github.com/castle-engine/demo-models/blob/master/animation/blender_skinned_animation/skinned_anim_run_animations_from_x3d.x3dv }
  procedure DoExportNodes;
  var
    N: TX3DNode;
    Anim: TAnimation;
  begin
    for N in ExportNodes do
      if N.X3DName <> '' then
        Result.ExportNode(N);

    { We check Unused below, as some nodes on Appearances and Nodes lists
      may be unused and will soon be freed by:

        X3DNodeList_FreeUnusedAndNil(Appearances);
        X3DNodeList_FreeUnusedAndNil(Nodes);

      This would result in having TX3DExport items for them with ExportedNode = nil
      (they will ne set to nil thanks to TX3DExport.SetExportedNode
      doing AddDestructionNotification).
      This is harmless now (all code should be prepared by TX3DExport.ExportNode
      to handle nil), but also pointless - better to not add a node at all,
      if we know it's not useful.
    }

    for N in Appearances do
      if (N.X3DName <> '') and (not N.Unused) then
        Result.ExportNode(N);

    for N in Nodes do
      if (N <> nil) and (N.X3DName <> '') and (not N.Unused) then
        Result.ExportNode(N);

    for Anim in Animations do
    begin
      N := Anim.TimeSensor;
      if N.X3DName <> '' then
        Result.ExportNode(N);
    end;
  end;

var
  Material: TPasGLTF.TMaterial;
  Animation: TPasGLTF.TAnimation;
begin
  Result := TX3DRootNode.Create('', BaseUrl);
  try
    // Set to nil local variables, to avoid nested try..finally..end construction
    Document := nil;
    DefaultAppearance := nil;
    Appearances := nil;
    Nodes := nil;
    ExportNodes := nil;
    SkinsToInitialize := nil;
    Animations := nil;
    Lights := nil;
    try
      Document := TMyGltfDocument.Create(Stream, BaseUrl);
      SkinsToInitialize := TSkinToInitializeList.Create([doOwnsValues]); // owns TSkinToInitialize instances
      Animations := TAnimationList.Create(true);
      Lights := TPunctualLights.Create;
      ExportNodes := TX3DNodeList.Create(false);

      ReadHeader;
      Lights.ReadHeader(Document);

      { Initialize DefaultAppearance.
        Testcase: floor of ~/sources/castle-engine/demo-models/gltf/punctual_lights/test_lights.gltf,
        it should use PBR (not be affected by PhongShading attribute). }
      DefaultAppearance := TGltfAppearanceNode.Create;
      DefaultAppearance.Material := TPhysicalMaterialNode.Create;
      DefaultAppearance.DoubleSided := false;

      // read appearances (called "materials" in glTF; in X3D "material" is something smaller)
      Appearances := TX3DNodeList.Create(false);
      for Material in Document.Materials do
        Appearances.Add(ReadAppearance(Material));

      // read main scene
      SceneGltf := nil;
      CurrentScene := TGroupNode.Create;
      Result.AddChildren(CurrentScene);
      Nodes := TX3DNodeList.Create(false);
      if Document.Scene <> -1 then
        ReadScene(Document.Scene, CurrentScene)
      else
      begin
        WritelnWarning('glTF does not specify a default scene to render. We will import the 1st scene, if available.');
        ReadScene(0, CurrentScene);
      end;

      // once appearances Used, UsedAsLit are set, fix them
      FixAppearances;

      // read animations
      for Animation in Document.Animations do
        ReadAnimation(Animation, Result);
      ReadSkins;
      DoExportNodes;
    finally
      FreeAndNil(Animations);
      FreeAndNil(SkinsToInitialize);
      FreeIfUnusedAndNil(DefaultAppearance);
      X3DNodeList_FreeUnusedAndNil(Appearances);
      { Note that some Nodes[...] items may be nil.

        While in glTF there are no gaps (the nodes are a list without gaps),
        but a particular Document.Scene may refer only to a subset of nodes,
        and our ReadNode reads them recursively.
        Unused nodes (not referred by Document.Scene) are left unprocessed,
        and their Nodes[...] remains nil.

        Still, X3DNodeList_FreeUnusedAndNil guarantees to handle it.
        Testcase: GLB from https://www.kenney.nl/assets/city-kit-suburban . }
      X3DNodeList_FreeUnusedAndNil(Nodes);
      FreeAndNil(ExportNodes);
      FreeAndNil(Lights);
      FreeAndNil(Document);
    end;
  except FreeAndNil(Result); raise end;
end;

{ Save glTF ---------------------------------------------------------------------- }

function Vector3ToGltf(const V: TVector3): TPasGLTF.TVector3;
begin
  Assert(SizeOf(V) = SizeOf(Result));
  Move(V, Result, SizeOf(Result));
end;

function Vector4ToGltf(const V: TVector4): TPasGLTF.TVector4;
begin
  Assert(SizeOf(V) = SizeOf(Result));
  Move(V, Result, SizeOf(Result));
end;

{ Convert X3D rotation (axis-angle) to glTF rotation (quaternion). }
function RotationToGltf(const AxisAngle: TVector4): TPasGLTF.TVector4;
var
  Q: TQuaternion;
begin
  Q := QuatFromAxisAngle(AxisAngle);
  Result := Vector4ToGltf(Q.Data.Vector4);
end;

type
  { Builds glTF binary buffer, buffer views, and accessors. }
  TGltfBufferBuilder = class
  strict private
    FDocument: TPasGLTF.TDocument;
    FBuffer: TPasGLTF.TBuffer;
    { Add to FBuffer.Data enough padding with 0 bytes to align its size to 4 bytes. }
    procedure EnsureAlign4;
  public
    constructor Create(ADocument: TPasGLTF.TDocument);
    { Add accessor for Vector3 data (positions, normals).
      Returns accessor index. }
    function AddAccessorVector3(const Vectors: TVector3List;
      const Target: TPasGLTF.TBufferView.TTargetType): Integer;
    { Add accessor for Vector2 data (texture coordinates).
      Returns accessor index. }
    function AddAccessorVector2(const Vectors: TVector2List): Integer;
    { Add accessor for Vector4 data (colors, tangents).
      Returns accessor index. }
    function AddAccessorVector4(const Vectors: TVector4List;
      const Target: TPasGLTF.TBufferView.TTargetType): Integer;
    { Add accessor for index data.
      Returns accessor index. }
    function AddAccessorIndices(const Indices: TInt32List): Integer;
    { Finalize the buffer (update byte length). }
    procedure Finalize;
  end;

constructor TGltfBufferBuilder.Create(ADocument: TPasGLTF.TDocument);
begin
  inherited Create;
  FDocument := ADocument;
  FBuffer := TPasGLTF.TBuffer.Create(FDocument);
  FDocument.Buffers.Add(FBuffer);

  // FBuffer.Data is already a TMemoryStream created by TBuffer.Create
  Assert(FBuffer.Data <> nil);

  // Note: we don't free FBuffer in our destructor, as it is owned by FDocument.
end;

procedure TGltfBufferBuilder.EnsureAlign4;
var
  Padding: Integer;
  PaddingByte: Byte;
begin
  Padding := FBuffer.Data.Size mod 4;
  if Padding <> 0 then
    Padding := 4 - Padding;

  PaddingByte := 0;
  while Padding > 0 do
  begin
    FBuffer.Data.WriteBuffer(PaddingByte, 1);
    Dec(Padding);
  end;
end;

function TGltfBufferBuilder.AddAccessorVector3(const Vectors: TVector3List;
  const Target: TPasGLTF.TBufferView.TTargetType): Integer;
var
  BufferView: TPasGLTF.TBufferView;
  Accessor: TPasGLTF.TAccessor;
  I: Integer;
  StartOffset: Int64;
  MinV, MaxV: TVector3;
begin
  if Vectors.Count = 0 then
    Exit(-1);

  EnsureAlign4;
  StartOffset := FBuffer.Data.Size;

  // Write data
  FBuffer.Data.WriteBuffer(Vectors.L[0], SizeOf(TVector3) * Vectors.Count);

  // Calculate min/max
  MinV := Vectors[0];
  MaxV := Vectors[0];
  for I := 1 to Vectors.Count - 1 do
  begin
    if Vectors.L[I].X < MinV.X then MinV.X := Vectors.L[I].X;
    if Vectors.L[I].Y < MinV.Y then MinV.Y := Vectors.L[I].Y;
    if Vectors.L[I].Z < MinV.Z then MinV.Z := Vectors.L[I].Z;
    if Vectors.L[I].X > MaxV.X then MaxV.X := Vectors.L[I].X;
    if Vectors.L[I].Y > MaxV.Y then MaxV.Y := Vectors.L[I].Y;
    if Vectors.L[I].Z > MaxV.Z then MaxV.Z := Vectors.L[I].Z;
  end;

  // Create BufferView
  BufferView := TPasGLTF.TBufferView.Create(FDocument);
  BufferView.Buffer := 0;
  BufferView.ByteOffset := StartOffset;
  BufferView.ByteLength := Vectors.Count * SizeOf(TVector3);
  BufferView.Target := Target;
  FDocument.BufferViews.Add(BufferView);

  // Create Accessor
  Accessor := TPasGLTF.TAccessor.Create(FDocument);
  Accessor.BufferView := FDocument.BufferViews.Count - 1;
  Accessor.ByteOffset := 0;
  Accessor.ComponentType := TPasGLTF.TAccessor.TComponentType.Float;
  Accessor.Type_ := TPasGLTF.TAccessor.TType.Vec3;
  Accessor.Count := Vectors.Count;
  Accessor.MinArray.Add([MinV.X, MinV.Y, MinV.Z]);
  Accessor.MaxArray.Add([MaxV.X, MaxV.Y, MaxV.Z]);
  FDocument.Accessors.Add(Accessor);

  Result := FDocument.Accessors.Count - 1;
end;

function TGltfBufferBuilder.AddAccessorVector2(const Vectors: TVector2List): Integer;
var
  BufferView: TPasGLTF.TBufferView;
  Accessor: TPasGLTF.TAccessor;
  I: Integer;
  StartOffset: Int64;
  MinV, MaxV: TVector2;
begin
  if Vectors.Count = 0 then
    Exit(-1);

  EnsureAlign4;
  StartOffset := FBuffer.Data.Size;

  // Write data
  FBuffer.Data.WriteBuffer(Vectors.L[0], SizeOf(TVector2) * Vectors.Count);

  // Calculate min/max
  MinV := Vectors[0];
  MaxV := Vectors[0];
  for I := 1 to Vectors.Count - 1 do
  begin
    if Vectors.L[I].X < MinV.X then MinV.X := Vectors.L[I].X;
    if Vectors.L[I].Y < MinV.Y then MinV.Y := Vectors.L[I].Y;
    if Vectors.L[I].X > MaxV.X then MaxV.X := Vectors.L[I].X;
    if Vectors.L[I].Y > MaxV.Y then MaxV.Y := Vectors.L[I].Y;
  end;

  // Create BufferView
  BufferView := TPasGLTF.TBufferView.Create(FDocument);
  BufferView.Buffer := 0;
  BufferView.ByteOffset := StartOffset;
  BufferView.ByteLength := Vectors.Count * SizeOf(TVector2);
  BufferView.Target := TPasGLTF.TBufferView.TTargetType.ArrayBuffer;
  FDocument.BufferViews.Add(BufferView);

  // Create Accessor
  Accessor := TPasGLTF.TAccessor.Create(FDocument);
  Accessor.BufferView := FDocument.BufferViews.Count - 1;
  Accessor.ByteOffset := 0;
  Accessor.ComponentType := TPasGLTF.TAccessor.TComponentType.Float;
  Accessor.Type_ := TPasGLTF.TAccessor.TType.Vec2;
  Accessor.Count := Vectors.Count;
  Accessor.MinArray.Add([MinV.X, MinV.Y]);
  Accessor.MaxArray.Add([MaxV.X, MaxV.Y]);
  FDocument.Accessors.Add(Accessor);

  Result := FDocument.Accessors.Count - 1;
end;

function TGltfBufferBuilder.AddAccessorVector4(const Vectors: TVector4List;
  const Target: TPasGLTF.TBufferView.TTargetType): Integer;
var
  BufferView: TPasGLTF.TBufferView;
  Accessor: TPasGLTF.TAccessor;
  I: Integer;
  StartOffset: Int64;
  MinV, MaxV: TVector4;
begin
  if Vectors.Count = 0 then
    Exit(-1);

  EnsureAlign4;
  StartOffset := FBuffer.Data.Size;

  // Write data
  FBuffer.Data.WriteBuffer(Vectors.L[0], SizeOf(TVector4) * Vectors.Count);

  // Calculate min/max
  MinV := Vectors[0];
  MaxV := Vectors[0];
  for I := 1 to Vectors.Count - 1 do
  begin
    if Vectors.L[I].X < MinV.X then MinV.X := Vectors.L[I].X;
    if Vectors.L[I].Y < MinV.Y then MinV.Y := Vectors.L[I].Y;
    if Vectors.L[I].Z < MinV.Z then MinV.Z := Vectors.L[I].Z;
    if Vectors.L[I].W < MinV.W then MinV.W := Vectors.L[I].W;
    if Vectors.L[I].X > MaxV.X then MaxV.X := Vectors.L[I].X;
    if Vectors.L[I].Y > MaxV.Y then MaxV.Y := Vectors.L[I].Y;
    if Vectors.L[I].Z > MaxV.Z then MaxV.Z := Vectors.L[I].Z;
    if Vectors.L[I].W > MaxV.W then MaxV.W := Vectors.L[I].W;
  end;

  // Create BufferView
  BufferView := TPasGLTF.TBufferView.Create(FDocument);
  BufferView.Buffer := 0;
  BufferView.ByteOffset := StartOffset;
  BufferView.ByteLength := Vectors.Count * SizeOf(TVector4);
  BufferView.Target := Target;
  FDocument.BufferViews.Add(BufferView);

  // Create Accessor
  Accessor := TPasGLTF.TAccessor.Create(FDocument);
  Accessor.BufferView := FDocument.BufferViews.Count - 1;
  Accessor.ByteOffset := 0;
  Accessor.ComponentType := TPasGLTF.TAccessor.TComponentType.Float;
  Accessor.Type_ := TPasGLTF.TAccessor.TType.Vec4;
  Accessor.Count := Vectors.Count;
  Accessor.MinArray.Add([MinV.X, MinV.Y, MinV.Z, MinV.W]);
  Accessor.MaxArray.Add([MaxV.X, MaxV.Y, MaxV.Z, MaxV.W]);
  FDocument.Accessors.Add(Accessor);

  Result := FDocument.Accessors.Count - 1;
end;

function TGltfBufferBuilder.AddAccessorIndices(const Indices: TInt32List): Integer;
var
  BufferView: TPasGLTF.TBufferView;
  Accessor: TPasGLTF.TAccessor;
  I: Integer;
  StartOffset: Int64;
  MinIdx, MaxIdx: Int32;
  UseShort: Boolean;
  ShortVal: UInt16;
begin
  if Indices.Count = 0 then
    Exit(-1);

  EnsureAlign4;
  StartOffset := FBuffer.Data.Size;

  // Calculate min/max and determine if we can use UnsignedShort
  MinIdx := Indices[0];
  MaxIdx := Indices[0];
  for I := 1 to Indices.Count - 1 do
  begin
    if Indices.L[I] < MinIdx then MinIdx := Indices.L[I];
    if Indices.L[I] > MaxIdx then MaxIdx := Indices.L[I];
  end;
  UseShort := (MaxIdx < 65536);

  // Write data
  if UseShort then
  begin
    for I := 0 to Indices.Count - 1 do
    begin
      ShortVal := Indices.L[I];
      FBuffer.Data.WriteBuffer(ShortVal, SizeOf(ShortVal));
    end;
  end else
  begin
    FBuffer.Data.WriteBuffer(Indices.L[0], SizeOf(UInt32) * Indices.Count);
  end;

  // Create BufferView
  BufferView := TPasGLTF.TBufferView.Create(FDocument);
  BufferView.Buffer := 0;
  BufferView.ByteOffset := StartOffset;
  if UseShort then
    BufferView.ByteLength := Indices.Count * SizeOf(UInt16)
  else
    BufferView.ByteLength := Indices.Count * SizeOf(UInt32);
  BufferView.Target := TPasGLTF.TBufferView.TTargetType.ElementArrayBuffer;
  FDocument.BufferViews.Add(BufferView);

  // Create Accessor
  Accessor := TPasGLTF.TAccessor.Create(FDocument);
  Accessor.BufferView := FDocument.BufferViews.Count - 1;
  Accessor.ByteOffset := 0;
  if UseShort then
    Accessor.ComponentType := TPasGLTF.TAccessor.TComponentType.UnsignedShort
  else
    Accessor.ComponentType := TPasGLTF.TAccessor.TComponentType.UnsignedInt;
  Accessor.Type_ := TPasGLTF.TAccessor.TType.Scalar;
  Accessor.Count := Indices.Count;
  Accessor.MinArray.Add(MinIdx);
  Accessor.MaxArray.Add(MaxIdx);
  FDocument.Accessors.Add(Accessor);

  Result := FDocument.Accessors.Count - 1;
end;

procedure TGltfBufferBuilder.Finalize;
begin
  FBuffer.ByteLength := FBuffer.Data.Size;
end;

type
  { Cache for materials during save. Maps X3D material node to glTF material index. }
  TMaterialCache = {$ifdef FPC}specialize{$endif} TDictionary<TX3DNode, Integer>;

  { Convert X3D lines (TLineSetNode, TIndexedLineSetNode) into glTF lines,
    that is: pairs of vertex indexes, each pair is a segment.
    Use by passing HandleRange to TAbstractGeometryNode.InternalMakeCoordRanges. }
  TLineGeometryRangesHelper = class
    { Add the segments here. }
    Indices: TInt32List;
    { X3D lines coordIndex, @nil if lines are not indexed. }
    CoordIndex: TMFLong;
    { X3D lines mode. }
    Mode: TLineMode;
    { Add to Indices the segments of one range of X3D lines. }
    procedure HandleRange(const RangeNumber: Cardinal;
      BeginIndex, EndIndex: Integer);
  end;

  { Context for saving glTF. }
  TGltfSaveContext = class
    Document: TPasGLTF.TDocument;
    BufferBuilder: TGltfBufferBuilder;
    MaterialCache: TMaterialCache;
    function GetOrCreateMaterial(const Appearance: TAppearanceNode): Integer;
    { Convert X3D geometry into a new glTF mesh.
      Returns @false if this geometry type is not supported.
      MeshIndex is the index of the new glTF mesh,
      or -1 if nothing was saved (e.g. empty or invalid geometry). }
    function ProcessGeometry(const Geometry: TAbstractGeometryNode;
      const State: TX3DGraphTraverseState;
      const MaterialIndex: Integer; out MeshIndex: Integer): Boolean;
    { Convert X3D shape into a new glTF mesh.
      Returns the index of the new glTF mesh, or -1 if nothing was saved. }
    function ProcessShape(const Shape: TShapeNode): Integer;
    { Process X3D Node into glTF.
      In a correct X3D graph, argument should always be TAbstractChildNode. }
    function ProcessChildNode(const Node: TX3DNode): Integer;
  end;

{ From X3D TAppearanceNode determine glTF TPasGLTF.TMaterial.TAlphaMode. }
function AlphaModeToGltf(const Appearance: TAppearanceNode;
  const Material: TAbstractMaterialNode): TPasGLTF.TMaterial.TAlphaMode;
begin
  case Appearance.AlphaMode of
    amMask  : Result := TPasGLTF.TMaterial.TAlphaMode.Mask;
    amBlend : Result := TPasGLTF.TMaterial.TAlphaMode.Blend;
    amOpaque: Result := TPasGLTF.TMaterial.TAlphaMode.Opaque;
    amAuto  :
      begin
        // TODO: TShape.AlphaChannel has better auto-detection in CGE
        if Material.MaterialInfo.Transparency > 0 then
          Result := TPasGLTF.TMaterial.TAlphaMode.Blend
        else
          Result := TPasGLTF.TMaterial.TAlphaMode.Opaque;
      end;
    else raise EInternalError.Create('Unexpected TAlphaMode value');
  end;
end;

{ Convert TPhysicalMaterialNode to glTF PBR material. Returns material index. }
function WritePhysicalMaterial(const Appearance: TAppearanceNode;
  const Material: TPhysicalMaterialNode;
  const Document: TPasGLTF.TDocument): Integer;
var
  GltfMaterial: TPasGLTF.TMaterial;
begin
  GltfMaterial := TPasGLTF.TMaterial.Create(Document);
  GltfMaterial.Name := Material.X3DName;

  // PBR metallic-roughness
  GltfMaterial.PBRMetallicRoughness.BaseColorFactor := Vector4ToGltf(
    Vector4(Material.BaseColor, 1 - Material.Transparency));
  GltfMaterial.PBRMetallicRoughness.MetallicFactor := Material.Metallic;
  GltfMaterial.PBRMetallicRoughness.RoughnessFactor := Material.Roughness;

  // Emissive
  GltfMaterial.EmissiveFactor := Vector3ToGltf(Material.EmissiveColor);

  GltfMaterial.AlphaMode := AlphaModeToGltf(Appearance, Material);

  Document.Materials.Add(GltfMaterial);
  Result := Document.Materials.Count - 1;
end;

{ Convert TUnlitMaterialNode to glTF unlit material. Returns material index. }
function WriteUnlitMaterial(const Appearance: TAppearanceNode;
  const Material: TUnlitMaterialNode;
  const Document: TPasGLTF.TDocument): Integer;
var
  GltfMaterial: TPasGLTF.TMaterial;
begin
  GltfMaterial := TPasGLTF.TMaterial.Create(Document);
  GltfMaterial.Name := Material.X3DName;

  // For unlit, baseColor carries the emissive color.
  GltfMaterial.PBRMetallicRoughness.BaseColorFactor := Vector4ToGltf(
    Vector4(Material.EmissiveColor, 1 - Material.Transparency));

  { Set other parameters as a fallback,
    in case client doesn't support KHR_materials_unlit.
    See https://github.com/KhronosGroup/glTF/tree/main/extensions/2.0/Khronos/KHR_materials_unlit :
    recommends "roughnessFactor is greater than 0.5".
    Also, this makes TPasGLTF.TMaterial.TPBRMetallicRoughness.GetEmpty
    calculate false (it compares only roughness, metallic factors),
    so we force serializing the PBRMetallicRoughness block. }
  GltfMaterial.PBRMetallicRoughness.MetallicFactor := 0;
  GltfMaterial.PBRMetallicRoughness.RoughnessFactor := 0.9;

  // Mark as unlit via extension
  GltfMaterial.Extensions.Add('KHR_materials_unlit', TPasJSONItemObject.Create);
  if Document.ExtensionsUsed.IndexOf('KHR_materials_unlit') = -1 then
    Document.ExtensionsUsed.Add('KHR_materials_unlit');

  GltfMaterial.AlphaMode := AlphaModeToGltf(Appearance, Material);

  Document.Materials.Add(GltfMaterial);
  Result := Document.Materials.Count - 1;
end;

{ Convert TMaterialNode (Phong) to glTF PBR material with approximation. Returns material index. }
function WritePhongMaterial(const Appearance: TAppearanceNode;
  const Material: TMaterialNode;
  const Document: TPasGLTF.TDocument): Integer;
var
  GltfMaterial: TPasGLTF.TMaterial;
  Roughness: Single;
begin
  //WritelnWarning('glTF', 'Phong material "%s" converted to PBR with approximation', [Material.X3DName]);

  GltfMaterial := TPasGLTF.TMaterial.Create(Document);
  GltfMaterial.Name := Material.X3DName;

  // Approximate PBR from Phong
  GltfMaterial.PBRMetallicRoughness.BaseColorFactor := Vector4ToGltf(
    Vector4(Material.DiffuseColor, 1 - Material.Transparency));

  // Convert shininess to roughness (rough approximation)
  // Shininess in X3D is 0..1, higher = shinier
  // Roughness in glTF is 0..1, higher = rougher
  // Using Sqrt as it's non-linear?
  // https://cientistavuador.github.io/articles/1_en-us.html
  // and it seems to look good.
  if Material.Shininess > 0 then
    Roughness := 1 - Sqrt(Material.Shininess) // rough approximation
  else
    Roughness := 1;
  GltfMaterial.PBRMetallicRoughness.RoughnessFactor := Roughness;
  GltfMaterial.PBRMetallicRoughness.MetallicFactor := 0; // Phong is typically non-metallic

  // Emissive
  GltfMaterial.EmissiveFactor := Vector3ToGltf(Material.EmissiveColor);

  GltfMaterial.AlphaMode := AlphaModeToGltf(Appearance, Material);

  Document.Materials.Add(GltfMaterial);
  Result := Document.Materials.Count - 1;
end;

function TGltfSaveContext.GetOrCreateMaterial(const Appearance: TAppearanceNode): Integer;
var
  Material: TAbstractMaterialNode;
begin
  if Appearance = nil then
    Exit(-1);

  // Check cache
  if MaterialCache.TryGetValue(Appearance, Result) then
    Exit;

  Material := Appearance.Material;
  if Material = nil then
    Exit(-1);

  if Material is TPhysicalMaterialNode then
    Result := WritePhysicalMaterial(
      Appearance, TPhysicalMaterialNode(Material), Document)
  else if Material is TUnlitMaterialNode then
    Result := WriteUnlitMaterial(
      Appearance, TUnlitMaterialNode(Material), Document)
  else if Material is TMaterialNode then
    Result := WritePhongMaterial(
      Appearance, TMaterialNode(Material), Document)
  else
  begin
    WritelnWarning('glTF', 'Unsupported material X3D type: %s', [Material.NiceName]);
    Exit(-1);
  end;

  MaterialCache.Add(Appearance, Result);
end;

procedure TLineGeometryRangesHelper.HandleRange(const RangeNumber: Cardinal;
  BeginIndex, EndIndex: Integer);

  { Vertex index at given position in the range. }
  function VertexIndex(const I: Integer): Int32;
  begin
    if CoordIndex <> nil then
      Result := CoordIndex.Items[I]
    else
      Result := I;
  end;

var
  I: Integer;
begin
  if Mode = lmPair then
  begin
    // the last (unmatched) vertex is ignored
    for I := 0 to (EndIndex - BeginIndex) div 2 - 1 do
      Indices.AddRange([
        VertexIndex(BeginIndex + 2 * I),
        VertexIndex(BeginIndex + 2 * I + 1)
      ]);
  end else
  begin
    for I := BeginIndex to EndIndex - 2 do
      Indices.AddRange([VertexIndex(I), VertexIndex(I + 1)]);
    // close the loop, unless it is just one segment
    if (Mode = lmLoop) and (EndIndex - BeginIndex > 2) then
      Indices.AddRange([VertexIndex(EndIndex - 1), VertexIndex(BeginIndex)]);
  end;
end;

function TGltfSaveContext.ProcessGeometry(const Geometry: TAbstractGeometryNode;
  const State: TX3DGraphTraverseState;
  const MaterialIndex: Integer; out MeshIndex: Integer): Boolean;
var
  Mesh: TPasGLTF.TMesh;
  Primitive: TPasGLTF.TMesh.TPrimitive;
  Mode: TPasGLTF.TMesh.TPrimitive.TMode;
  Positions: TVector3List;
  Normals: TVector3List;
  TexCoords: TVector2List;
  Indices: TInt32List;
  CoordNode: TCoordinateNode;
  NormalNode: TNormalNode;
  TexCoordNode: TTextureCoordinateNode;
  Coords: TMFVec3f;
  LinesHelper: TLineGeometryRangesHelper;
  I, J, FaceStart, FaceVertexCount: Integer;
  TriSet: TIndexedTriangleSetNode;
  NonIndexedSet: TAbstractComposedGeometryNode;
  IndexedFaceSet: TIndexedFaceSetNode;
  CoordIndices: TInt32List;
  PosAccessor, NormAccessor, TexAccessor, IdxAccessor: Integer;
begin
  Result := False;
  MeshIndex := -1;
  Mode := TPasGLTF.TMesh.TPrimitive.TMode.Triangles;
  Positions := nil;
  Normals := nil;
  TexCoords := nil;
  Indices := nil;

  try
    // Handle TIndexedFaceSetNode (common proxy for Box, Sphere, etc.)
    if Geometry is TIndexedFaceSetNode then
    begin
      IndexedFaceSet := TIndexedFaceSetNode(Geometry);
      if IndexedFaceSet.Coord = nil then Exit;
      CoordNode := IndexedFaceSet.Coord as TCoordinateNode;
      if CoordNode = nil then Exit;

      Positions := TVector3List.Create;
      Positions.Assign(CoordNode.FdPoint.Items);

      // Get normals if available
      if (IndexedFaceSet.Normal <> nil) and (IndexedFaceSet.Normal is TNormalNode) then
      begin
        NormalNode := TNormalNode(IndexedFaceSet.Normal);
        Normals := TVector3List.Create;
        Normals.Assign(NormalNode.FdVector.Items);
      end;

      // Get texture coordinates if available
      if (IndexedFaceSet.TexCoord <> nil) and (IndexedFaceSet.TexCoord is TTextureCoordinateNode) then
      begin
        TexCoordNode := TTextureCoordinateNode(IndexedFaceSet.TexCoord);
        TexCoords := TVector2List.Create;
        TexCoords.Assign(TexCoordNode.FdPoint.Items);
      end;

      // Convert indexed face set to triangles
      // IndexedFaceSet uses -1 as face separator
      Indices := TInt32List.Create;
      CoordIndices := IndexedFaceSet.FdCoordIndex.Items;
      FaceStart := 0;
      I := 0;
      while I <= CoordIndices.Count do
      begin
        // Check for end of face (-1) or end of list
        if (I = CoordIndices.Count) or (CoordIndices[I] < 0) then
        begin
          FaceVertexCount := I - FaceStart;
          // Triangulate the face using fan triangulation
          if FaceVertexCount >= 3 then
          begin
            for J := 0 to FaceVertexCount - 3 do
            begin
              Indices.Add(CoordIndices[FaceStart]);
              Indices.Add(CoordIndices[FaceStart + J + 1]);
              Indices.Add(CoordIndices[FaceStart + J + 2]);
            end;
          end;
          FaceStart := I + 1;
        end;
        Inc(I);
      end;

      Result := True;
    end
    // Handle TIndexedTriangleSetNode
    else if Geometry is TIndexedTriangleSetNode then
    begin
      TriSet := TIndexedTriangleSetNode(Geometry);
      CoordNode := TriSet.Coord as TCoordinateNode;
      if CoordNode = nil then Exit;

      Positions := TVector3List.Create;
      Positions.Assign(CoordNode.FdPoint.Items);

      // Get indices
      Indices := TInt32List.Create;
      Indices.Assign(TriSet.FdIndex.Items);

      // Get normals if available
      if (TriSet.Normal <> nil) and (TriSet.Normal is TNormalNode) then
      begin
        NormalNode := TNormalNode(TriSet.Normal);
        Normals := TVector3List.Create;
        Normals.Assign(NormalNode.FdVector.Items);
      end;

      // Get texture coordinates if available
      if (TriSet.TexCoord <> nil) and (TriSet.TexCoord is TTextureCoordinateNode) then
      begin
        TexCoordNode := TTextureCoordinateNode(TriSet.TexCoord);
        TexCoords := TVector2List.Create;
        TexCoords.Assign(TexCoordNode.FdPoint.Items);
      end;

      Result := True;
    end
    // Handle TTriangleSetNode and TQuadSetNode (non-indexed)
    else if (Geometry is TTriangleSetNode) or (Geometry is TQuadSetNode) then
    begin
      NonIndexedSet := TAbstractComposedGeometryNode(Geometry);
      CoordNode := NonIndexedSet.Coord as TCoordinateNode;
      if CoordNode = nil then Exit;

      Positions := TVector3List.Create;
      Positions.Assign(CoordNode.FdPoint.Items);

      // Get normals if available
      if (NonIndexedSet.Normal <> nil) and (NonIndexedSet.Normal is TNormalNode) then
      begin
        NormalNode := TNormalNode(NonIndexedSet.Normal);
        Normals := TVector3List.Create;
        Normals.Assign(NormalNode.FdVector.Items);
      end;

      // Get texture coordinates if available
      if (NonIndexedSet.TexCoord <> nil) and (NonIndexedSet.TexCoord is TTextureCoordinateNode) then
      begin
        TexCoordNode := TTextureCoordinateNode(NonIndexedSet.TexCoord);
        TexCoords := TVector2List.Create;
        TexCoords.Assign(TexCoordNode.FdPoint.Items);
      end;

      { Split each quad into 2 triangles.
        Remaining vertexes, if count is not a multiple of 4, are ignored. }
      if Geometry is TQuadSetNode then
      begin
        Indices := TInt32List.Create;
        for I := 0 to Positions.Count div 4 - 1 do
          Indices.AddRange([4 * I, 4 * I + 1, 4 * I + 2, 4 * I, 4 * I + 2, 4 * I + 3]);
      end;

      Result := True;
    end
    // Handle TLineSetNode and TIndexedLineSetNode, as glTF lines
    else if (Geometry is TLineSetNode) or (Geometry is TIndexedLineSetNode) then
    begin
      Coords := Geometry.InternalCoordinates(State);
      if Coords = nil then Exit;

      Positions := TVector3List.Create;
      Positions.Assign(Coords.Items);

      Indices := TInt32List.Create;
      LinesHelper := TLineGeometryRangesHelper.Create;
      try
        LinesHelper.Indices := Indices;
        LinesHelper.CoordIndex := Geometry.CoordIndexField; // nil for TLineSetNode
        if Geometry is TLineSetNode then
          LinesHelper.Mode := TLineSetNode(Geometry).Mode
        else
          LinesHelper.Mode := TIndexedLineSetNode(Geometry).Mode;
        Geometry.InternalMakeCoordRanges(State, {$ifdef FPC}@{$endif} LinesHelper.HandleRange);
      finally FreeAndNil(LinesHelper) end;
      Mode := TPasGLTF.TMesh.TPrimitive.TMode.Lines;

      Result := True;
    end;

    if not Result then Exit;

    { Nothing to save. Note that empty Indices would make glTF primitive
      non-indexed (using all vertexes in order), so avoid this too. }
    if (Positions.Count = 0) or
       ((Indices <> nil) and (Indices.Count = 0)) then
      Exit;

    // Invalid indexes would make invalid glTF
    if Indices <> nil then
      for I := 0 to Indices.Count - 1 do
        if (Indices[I] < 0) or (Indices[I] >= Positions.Count) then
        begin
          WritelnWarning('glTF', 'Invalid vertex index %d (only %d vertexes) in %s, not saving it', [
            Indices[I],
            Positions.Count,
            Geometry.NiceName
          ]);
          Exit;
        end;

    // Create mesh and primitive
    Mesh := TPasGLTF.TMesh.Create(Document);
    Mesh.Name := Geometry.X3DName;

    Primitive := TPasGLTF.TMesh.TPrimitive.Create(Document);
    Primitive.Mode := Mode;
    Primitive.Material := MaterialIndex;

    // Add position accessor
    PosAccessor := BufferBuilder.AddAccessorVector3(Positions,
      TPasGLTF.TBufferView.TTargetType.ArrayBuffer);
    if PosAccessor >= 0 then
      Primitive.Attributes.Add('POSITION', PosAccessor);

    // Add normal accessor
    if Normals <> nil then
    begin
      NormAccessor := BufferBuilder.AddAccessorVector3(Normals,
        TPasGLTF.TBufferView.TTargetType.ArrayBuffer);
      if NormAccessor >= 0 then
        Primitive.Attributes.Add('NORMAL', NormAccessor);
    end;

    // Add texcoord accessor
    if TexCoords <> nil then
    begin
      TexAccessor := BufferBuilder.AddAccessorVector2(TexCoords);
      if TexAccessor >= 0 then
        Primitive.Attributes.Add('TEXCOORD_0', TexAccessor);
    end;

    // Add indices accessor
    if Indices <> nil then
    begin
      IdxAccessor := BufferBuilder.AddAccessorIndices(Indices);
      if IdxAccessor >= 0 then
        Primitive.Indices := IdxAccessor;
    end;

    Mesh.Primitives.Add(Primitive);
    Document.Meshes.Add(Mesh);
    MeshIndex := Document.Meshes.Count - 1;
  finally
    FreeAndNil(Positions);
    FreeAndNil(Normals);
    FreeAndNil(TexCoords);
    FreeAndNil(Indices);
  end;
end;

function TGltfSaveContext.ProcessShape(const Shape: TShapeNode): Integer;
var
  Geometry: TAbstractGeometryNode;
  ProxyState: TX3DGraphTraverseState;
  ProxyGeometry: TAbstractGeometryNode;
  MaterialIndex: Integer;
begin
  Result := -1;
  if Shape.Geometry = nil then Exit;

  Geometry := Shape.Geometry;

  { Text proxy is a set of quads, that only make sense with the font texture.
    We don't save it, it would be just a set of rectangles in glTF. }
  if Geometry is TTextNode then
  begin
    WritelnWarning('glTF', 'Unsupported geometry: %s', [Geometry.ClassName]);
    Exit;
  end;

  MaterialIndex := GetOrCreateMaterial(Shape.Appearance);

  // Try to handle geometry directly
  ProxyState := TX3DGraphTraverseState.Create;
  try
    ProxyState.ShapeNode := Shape;

    if not ProcessGeometry(Geometry, ProxyState, MaterialIndex, Result) then
    begin
      // Try using Proxy
      ProxyGeometry := Geometry.Proxy(ProxyState);
      if ProxyGeometry <> nil then
      begin
        try
          if not ProcessGeometry(ProxyGeometry, ProxyState, MaterialIndex, Result) then
            WritelnWarning('glTF', 'Unsupported geometry: %s, proxy to %s', [
              Geometry.ClassName,
              ProxyGeometry.ClassName
            ]);
        finally
          FreeAndNil(ProxyGeometry);
        end;
      end else
        WritelnWarning('glTF', 'Unsupported geometry: %s, no proxy', [
          Geometry.ClassName
        ]);
    end;
  finally
    FreeAndNil(ProxyState);
  end;
end;

function TGltfSaveContext.ProcessChildNode(const Node: TX3DNode): Integer;
var
  GltfNode: TPasGLTF.TNode;
  Transform: TTransformNode;
  Group: TAbstractGroupingNode;
  Shape: TShapeNode;
  ChildNode: TX3DNode;
  ChildIndex: Integer;
  I: Integer;
begin
  Result := -1;

  if Node is TShapeNode then
  begin
    Shape := TShapeNode(Node);

    // Create a node for this shape, without a mesh (-1) if nothing was saved
    GltfNode := TPasGLTF.TNode.Create(Document);
    GltfNode.Name := Shape.X3DName;
    GltfNode.Mesh := ProcessShape(Shape);
    Document.Nodes.Add(GltfNode);
    Result := Document.Nodes.Count - 1;
  end else
  if Node is TTransformNode then
  begin
    Transform := TTransformNode(Node);

    GltfNode := TPasGLTF.TNode.Create(Document);
    GltfNode.Name := Transform.X3DName;
    GltfNode.Translation := Vector3ToGltf(Transform.Translation);
    GltfNode.Rotation := RotationToGltf(Transform.Rotation);
    GltfNode.Scale := Vector3ToGltf(Transform.Scale);
    Document.Nodes.Add(GltfNode);
    Result := Document.Nodes.Count - 1;

    // Process children
    for I := 0 to Transform.FdChildren.Count - 1 do
    begin
      ChildNode := Transform.FdChildren[I];
      ChildIndex := ProcessChildNode(ChildNode);
      if ChildIndex >= 0 then
        GltfNode.Children.Add(ChildIndex);
    end;
  end
  else
  if Node is TAbstractGroupingNode then
  begin
    Group := TAbstractGroupingNode(Node);

    GltfNode := TPasGLTF.TNode.Create(Document);
    GltfNode.Name := Group.X3DName;
    Document.Nodes.Add(GltfNode);
    Result := Document.Nodes.Count - 1;

    // Process children
    for I := 0 to Group.FdChildren.Count - 1 do
    begin
      ChildNode := Group.FdChildren[I];
      ChildIndex := ProcessChildNode(ChildNode);
      if ChildIndex >= 0 then
        GltfNode.Children.Add(ChildIndex);
    end;
  end;
end;

{ Save glTF, either JSON or binary (GLB). }
procedure SaveGLTF(const Node: TX3DRootNode; const Stream: TStream;
  const SaveOptions: TCastleSceneSaveOptions; const IsBinary: Boolean);

  function JsonFormatted: Boolean;
  begin
    Result := (SaveOptions <> nil) and SaveOptions.GltfJsonFormatted;
  end;

var
  Document: TPasGLTF.TDocument;
  Context: TGltfSaveContext;
  Scene: TPasGLTF.TScene;
  ChildNode: TX3DNode;
  ChildIndex: Integer;
  I: Integer;
begin
  Document := TPasGLTF.TDocument.Create;
  try
    // Set asset metadata
    Document.Asset.Version := '2.0';
    if (SaveOptions <> nil) and (SaveOptions.Generator <> '') then
      Document.Asset.Generator := SaveOptions.Generator
    else
      Document.Asset.Generator := 'Castle Game Engine';

    Context := TGltfSaveContext.Create;
    try
      Context.Document := Document;
      Context.BufferBuilder := TGltfBufferBuilder.Create(Document);
      Context.MaterialCache := TMaterialCache.Create;

      // Create default scene
      Scene := TPasGLTF.TScene.Create(Document);
      Scene.Name := 'Scene';
      Document.Scenes.Add(Scene);
      Document.Scene := 0;

      // Process all root children
      for I := 0 to Node.FdChildren.Count - 1 do
      begin
        ChildNode := Node.FdChildren[I];
        ChildIndex := Context.ProcessChildNode(ChildNode);
        if ChildIndex >= 0 then
          Scene.Nodes.Add(ChildIndex);
      end;

      // Finalize buffer
      Context.BufferBuilder.Finalize;

      // For JSON output, embed buffer data as base64
      // For binary output (GLB), the data stays in the buffer
      if not IsBinary then
      begin
        // we always have 1 buffer for now, created by 1 TGltfBufferBuilder
        Assert(Document.Buffers.Count = 1);
        Document.Buffers[0].SetEmbeddedResourceData;
      end;
    finally
      FreeAndNil(Context.MaterialCache);
      FreeAndNil(Context.BufferBuilder);
      FreeAndNil(Context);
    end;

    Document.SaveToStream(Stream, IsBinary, JsonFormatted);
  finally
    FreeAndNil(Document);
  end;
end;

procedure SaveGLTF_Binary(const Node: TX3DRootNode; const Stream: TStream;
  const SaveOptions: TCastleSceneSaveOptions);
begin
  SaveGLTF(Node, Stream, SaveOptions, true);
end;

procedure SaveGLTF_Json(const Node: TX3DRootNode; const Stream: TStream;
  const SaveOptions: TCastleSceneSaveOptions);
begin
  SaveGLTF(Node, Stream, SaveOptions, false);
end;

var
  ModelFormat: TModelFormat;
initialization
  ModelFormat := TModelFormat.Create;
  ModelFormat.OnLoad := {$ifdef FPC}@{$endif} LoadGLTF;
  ModelFormat.OnLoadForceMemoryStream := true;
  ModelFormat.OnSave := {$ifdef FPC}@{$endif} SaveGLTF_Binary;
  ModelFormat.MimeTypes.Add('model/gltf-binary');
  ModelFormat.FileFilterName := 'glTF Binary (*.glb)';
  ModelFormat.Extensions.Add('.glb');
  RegisterModelFormat(ModelFormat);

  ModelFormat := TModelFormat.Create;
  ModelFormat.OnLoad := {$ifdef FPC}@{$endif} LoadGLTF;
  ModelFormat.OnLoadForceMemoryStream := true;
  ModelFormat.OnSave := {$ifdef FPC}@{$endif} SaveGLTF_Json;
  ModelFormat.MimeTypes.Add('model/gltf+json');
  ModelFormat.FileFilterName := 'glTF JSON (*.gltf)';
  ModelFormat.Extensions.Add('.gltf');
  RegisterModelFormat(ModelFormat);
end.
