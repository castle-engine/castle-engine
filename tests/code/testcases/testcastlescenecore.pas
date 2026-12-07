// -*- compile-command: "./test_single_testcase.sh TTestSceneCore" -*-
{
  Copyright 2020-2026 Michalis Kamburelis.

  This file is part of "Castle Game Engine".

  "Castle Game Engine" is free software; see the file COPYING.md,
  included in this distribution, for details about the copyright.

  "Castle Game Engine" is distributed in the hope that it will be useful,
  but WITHOUT ANY WARRANTY; without even the implied warranty of
  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

  ----------------------------------------------------------------------------
}

{ Test CastleSceneCore unit. }
unit TestCastleSceneCore;

interface

uses
  Classes, SysUtils,
  CastleTester, CastleSceneCore, X3DNodes, X3DFields, X3DTime;

type
  TTestSceneCore = class(TCastleTestCase)
  strict private
    SearchingForDescription: string;
    WarningFlag: Boolean;
    { Used by TestTimeSensorCycleEvents. }
    CycleEventsLog: TStringList;
    LastFraction: Single;
    function SearchingForDescriptionCallback(Node: TX3DNode): Pointer;
    procedure NodeMultipleTimesWarning(const Category, S: string);
    procedure OnWarningFlag(const Category, S: string);
    { Used by TestTimeSensorCycleEvents. }
    procedure CycleEventReceive(
      const Event: TX3DEvent; const Value: TX3DField; const Time: TX3DTime);
    procedure FractionReceive(
      const Event: TX3DEvent; const Value: TX3DField; const Time: TX3DTime);
    { Load scene and expect a warning during loading.
      Raises error if no warnings occurred. }
    procedure LoadSceneRequireWarning(const Scene: TCastleSceneCore; const Url: String);
  published
    procedure TestBorderManifoldEdges;
    procedure TestIterator;
    { $define ITERATOR_SPEED_TEST}
    {$ifdef ITERATOR_SPEED_TEST}
    procedure TestIteratorSpeed;
    {$endif ITERATOR_SPEED_TEST}
    procedure TestFind;
    procedure TestViewpointBillboardTricky;
    procedure TestManifold;
    { Manifold and border edges of meshes with known edges:
      open meshes, an edge with 3 neighbors, inconsistent ordering, -0. }
    procedure TestManifoldAndBorderEdgesPairs;
    procedure TestMultipleScenesOneNodeIncorrect;
    procedure TestMultipleScenesOneNodeCorrect;
    procedure TestSpineUtf8Names;
    procedure TestSpineUtf8Escapes;
    procedure TestAnimsInSwitch;
    procedure TestLoadGzipped;
    procedure TestStarlingAndAnchors;
    procedure TestCocos;
    procedure TestImageAsNode;
    procedure TestPlayStopAnim;
    procedure TestFontStyleChanges;
    procedure TestUnassociate;
    procedure TestUnassociate2;
    procedure TestUnassociate3;
    procedure TestUnassociateChangeMaterialOneLeft;
    procedure TestUnassociateChangeMaterialSharedAppearance;
    procedure TestUnassociateChangeAppearance;
    procedure TestUnassociateAbstractPrimitive;
    procedure TestUnassociateAbstractPrimitiveSimplified;
    procedure TestNonGenericNode;
    {$ifdef GENERIC_METHODS}
    procedure TestGenericNode;
    {$endif}
    procedure TestNonGenericNodeAndFindNodeOptions;
    procedure TestGeometryNodesInShape;
    procedure TestExposedTransforms;
    //procedure TestInternalNodesReadOnly;
    procedure TestValidScene;
    procedure TestInternalDetectedWholeSceneManifold;
    procedure TestMaterialInfo;
    procedure TestRadiusProjectionNearFromSizeOrNot;
    procedure TestTransformChangeThenChangedAll;
    procedure TestIsBoundRouteDuringChangedAll;
    { Test loading MorphTargets, MorphTarget, CoordinateInterpolator1D
      and routing interpolator output to MorphTargets.weights. }
    procedure TestMorphTargets;
    { Load changes camera to the initial viewpoint immediately,
      without animated transition.
      But later viewpoint binding (not from Load) is still animated. }
    procedure TestLoadViewpointImmediate;
    { Like castle-model-viewer "Reopen": camera set right after Load remains.
      See https://github.com/castle-engine/castle-model-viewer/issues/150 . }
    procedure TestReloadKeepsCamera;
    { Anchor to "other_file#viewpoint_name" changes camera
      to the viewpoint_name immediately, without animated transition. }
    procedure TestAnchorViewpointImmediate;
    { TimeSensor sends cycleCount, cycleComplete, cycleCompleteTime
      (for both looping and non-looping sensors),
      in correct order relative to cycleTime and isActive. }
    procedure TestTimeSensorCycleEvents;
  end;

implementation

uses X3DLoad, CastleVectors, CastleShapes,
  CastleTimeUtils, CastleStringUtils, CastleViewport, CastleBoxes,
  CastleFilesUtils, CastleScene, CastleTransform, CastleApplicationProperties,
  CastleUriUtils, CastleColors, CastleRenderOptions, CastleTestUtils,
  CastleCameras, CastleUtils, CastleTriangles, CastleShapeInternalShadowVolumes;

procedure TTestSceneCore.TestManifoldAndBorderEdgesPairs;

  { Scene with one shape: the triangles (3 points each). }
  function TrianglesScene(const Points: array of TVector3): TCastleSceneCore;
  var
    Coord: TCoordinateNode;
    Geometry: TTriangleSetNode;
    Shape: TShapeNode;
    Root: TX3DRootNode;
  begin
    Coord := TCoordinateNode.Create;
    Coord.SetPoint(Points);
    Geometry := TTriangleSetNode.Create;
    Geometry.Coord := Coord;
    { the order of points matters, don't let it be changed }
    Geometry.Ccw := true;
    Geometry.Solid := true;
    Shape := TShapeNode.Create;
    Shape.Geometry := Geometry;
    Root := TX3DRootNode.Create;
    Root.AddChildren(Shape);
    Result := TCastleSceneCore.Create(nil);
    Result.Load(Root, true);
  end;

  function OnlyShape(const Scene: TCastleSceneCore): TShape;
  begin
    AssertEquals(1, Scene.Shapes.TraverseList(false).Count);
    Result := Scene.Shapes.TraverseList(false)[0];
  end;

  { Check that each manifold edge is between its 2 triangles,
    going the other way in each, and each border edge is in its triangle. }
  procedure CheckEdgesTriangles(const Shape: TShape);
  var
    SV: TShapeShadowVolumes;
    Triangles: TTriangle3List;
    I, J: Integer;
    E: TEdge;
    T0, T1: TTriangle3;
    Found: Boolean;
  begin
    SV := Shape.InternalShadowVolumes;
    Triangles := SV.TrianglesListShadowCasters;
    for I := 0 to SV.ManifoldEdges.Count - 1 do
    begin
      E := SV.ManifoldEdges.L[I];
      T0 := Triangles.L[E.Triangles[0]];
      T1 := Triangles.L[E.Triangles[1]];
      AssertTrue(E.Triangles[0] <> E.Triangles[1]);
      AssertTrue(TVector3.PerfectlyEquals(T0.Data[E.VertexIndex], E.V0));
      AssertTrue(TVector3.PerfectlyEquals(T0.Data[(E.VertexIndex + 1) mod 3], E.V1));
      { T1 has the edge V1 -> V0 }
      Found := false;
      for J := 0 to 2 do
        if TVector3.PerfectlyEquals(T1.Data[J], E.V1) and
           TVector3.PerfectlyEquals(T1.Data[(J + 1) mod 3], E.V0) then
          Found := true;
      AssertTrue(Found);
    end;
    for I := 0 to SV.BorderEdges.Count - 1 do
    begin
      E := SV.BorderEdges.L[I];
      T0 := Triangles.L[E.Triangles[0]];
      AssertTrue(TVector3.PerfectlyEquals(T0.Data[E.VertexIndex], E.V0));
      AssertTrue(TVector3.PerfectlyEquals(T0.Data[(E.VertexIndex + 1) mod 3], E.V1));
      { not marked as matched (CalculateDetectedWholeSceneManifold uses this) }
      AssertTrue(E.Triangles[1] <> High(Cardinal));
    end;
  end;

  procedure CheckCounts(const Points: array of TVector3;
    const ExpectedManifold, ExpectedBorder: Integer);
  var
    Scene: TCastleSceneCore;
    Shape: TShape;
  begin
    Scene := TrianglesScene(Points);
    try
      Shape := OnlyShape(Scene);
      AssertEquals(ExpectedManifold, Shape.InternalShadowVolumes.ManifoldEdges.Count);
      AssertEquals(ExpectedBorder, Shape.InternalShadowVolumes.BorderEdges.Count);
      CheckEdgesTriangles(Shape);
    finally FreeAndNil(Scene) end;
  end;

var
  Points: array of TVector3;
  I: Integer;
begin
  { one triangle: 3 border edges }
  CheckCounts([
    Vector3(0, 0, 0), Vector3(1, 0, 0), Vector3(0, 1, 0)
  ], 0, 3);

  { a quad (2 triangles): the diagonal is manifold, 4 border edges }
  CheckCounts([
    Vector3(0, 0, 0), Vector3(1, 0, 0), Vector3(1, 1, 0),
    Vector3(0, 0, 0), Vector3(1, 1, 0), Vector3(0, 1, 0)
  ], 1, 4);

  { 100 separate quads (as in level geometry, nothing shared between them) }
  SetLength(Points, 100 * 6);
  for I := 0 to 99 do
  begin
    Points[I * 6    ] := Vector3(I * 2    , 0, 0);
    Points[I * 6 + 1] := Vector3(I * 2 + 1, 0, 0);
    Points[I * 6 + 2] := Vector3(I * 2 + 1, 1, 0);
    Points[I * 6 + 3] := Vector3(I * 2    , 0, 0);
    Points[I * 6 + 4] := Vector3(I * 2 + 1, 1, 0);
    Points[I * 6 + 5] := Vector3(I * 2    , 1, 0);
  end;
  CheckCounts(Points, 100, 400);

  { a tetrahedron (closed): 6 manifold edges, no border }
  CheckCounts([
    Vector3(0, 0, 0), Vector3(0, 1, 0), Vector3(1, 0, 0),
    Vector3(0, 0, 0), Vector3(1, 0, 0), Vector3(0, 0, 1),
    Vector3(1, 0, 0), Vector3(0, 1, 0), Vector3(0, 0, 1),
    Vector3(0, 1, 0), Vector3(0, 0, 0), Vector3(0, 0, 1)
  ], 6, 0);

  { an edge with 3 neighbors (from (0,0,0) to (1,0,0)): 2 of them pair up,
    the third stays a border edge; with the other edges: 1 manifold, 7 border }
  CheckCounts([
    Vector3(0, 0, 0), Vector3(1, 0, 0), Vector3(0, 1, 0),
    Vector3(1, 0, 0), Vector3(0, 0, 0), Vector3(0, -1, 0),
    Vector3(0, 0, 0), Vector3(1, 0, 0), Vector3(0, 0, 1)
  ], 1, 7);

  { 2 triangles sharing an edge in the same direction (inconsistent ordering):
    they don't pair }
  CheckCounts([
    Vector3(0, 0, 0), Vector3(1, 0, 0), Vector3(0, 1, 0),
    Vector3(0, 0, 0), Vector3(1, 0, 0), Vector3(0, -1, 0)
  ], 0, 6);

  { -0 and 0 are the same position (TVector3.PerfectlyEquals) }
  CheckCounts([
    Vector3(0, 0, 0), Vector3(1, 0, 0), Vector3(1, 1, 0),
    Vector3(-0.0, -0.0, -0.0), Vector3(1, 1, 0), Vector3(0, 1, 0)
  ], 1, 4);
end;

procedure TTestSceneCore.TestBorderManifoldEdges;
var
  Scene: TCastleSceneCore;
  Manifold, Border: Cardinal;
begin
  Scene := TCastleSceneCore.Create(nil);
  try
    Scene.Load('castle-data:/model_manifold.wrl');
    Scene.EdgesCount(Manifold, Border);
    AssertEquals(0, Border);
  finally FreeAndNil(Scene) end;
end;

{$ifdef ITERATOR_SPEED_TEST}
procedure TTestSceneCore.TestIteratorSpeed;

  procedure CheckIteratorSpeed(const FileName: string;
    const TestCount: Integer = 1000);
  var
    Scene: TCastleSceneCore;
    List: TShapesList;
    SI: TShapeTreeIterator;
    OnlyActive: boolean;
    I: Integer;
    Test: Integer;
  begin
    Writeln('CheckIteratorSpeed on ', FileName);

    Scene := TCastleSceneCore.Create(nil);
    try
      Scene.Load(FileName);
      for OnlyActive := false to true do
      begin
        ProcessTimerBegin;
        for Test := 0 to TestCount - 1 do
        begin
          List := TShapesList.Create(Scene.Shapes, OnlyActive);
          for I := 0 to List.Count - 1 do
            { Just do anything that requires access to List[I] }
            PointerToStr(List[I].Geometry);
          FreeAndNil(List);
        end;
        Writeln('TShapesList traverse: ', ProcessTimerEnd:1:2);

        ProcessTimerBegin;
        for Test := 0 to TestCount - 1 do
        begin
          SI := TShapeTreeIterator.Create(Scene.Shapes, OnlyActive);
          while SI.GetNext do
            PointerToStr(SI.Current.Geometry);
          FreeAndNil(SI);
        end;
        Writeln('TShapeTreeIterator: ', ProcessTimerEnd:1:2);

      end;
    finally FreeAndNil(Scene) end;
  end;

begin
  CheckIteratorSpeed('../../demo_models/x3d/deranged_house_final.x3dv');
  CheckIteratorSpeed('../../demo_models/x3d/anchor_test.x3dv');
  CheckIteratorSpeed('../../demo_models/x3d/switches_and_transforms.x3dv');
  CheckIteratorSpeed('../../demo_models/x3d/key_sensor.x3dv');

  CheckIteratorSpeed('castle-data:/switches_and_transforms_2.x3dv');
  CheckIteratorSpeed('castle-data:/key_sensor_2.x3dv');

  CheckIteratorSpeed('/home/michalis/sources/rrtankticks2/rrtankticks3/rrtt.wrl',
    10); { smaller TestCount, as it's quite slow }
end;
{$endif ITERATOR_SPEED_TEST}

procedure TTestSceneCore.TestIterator;

  procedure CheckIterator(const FileName: string);
  var
    Scene: TCastleSceneCore;
    List: TShapeList;
    SI: TShapeTreeIterator;
    OnlyActive: boolean;
    I: Integer;
  begin
    Scene := TCastleSceneCore.Create(nil);
    try
      Scene.Load(FileName);
      for OnlyActive := false to true do
      begin
        { Compare the simple iterator implementation (that just calls
          Traverse and gathers results to the list) with actual sophisticated
          implementation in TShapeTreeIterator. }
        List := TShapeList.Create(Scene.Shapes, OnlyActive);
        SI := TShapeTreeIterator.Create(Scene.Shapes, OnlyActive);
        for I := 0 to List.Count - 1 do
        begin
          AssertTrue('SI.GetNext', SI.GetNext);
          AssertTrue('SI.Current', SI.Current = List[I]);
        end;
        AssertTrue('not SI.GetNext', not SI.GetNext);

//        writeln('done for ', FileName, ' active: ', OnlyActive, ' count is ', List.Count);

        FreeAndNil(List);
        FreeAndNil(SI);
      end;
    finally FreeAndNil(Scene) end;
  end;

begin
  CheckIterator('castle-data:/demo-models-copy/deranged_house_final.x3dv');
  CheckIterator('castle-data:/demo-models-copy/anchor_test.x3dv');
  CheckIterator('castle-data:/switches_and_transforms_2.x3dv');
  CheckIterator('castle-data:/key_sensor_2.x3dv');
  CheckIterator('castle-data:/extrusion_empty_spine.x3dv');
  CheckIterator('castle-data:/extrusion_empty_cross_section.x3dv');
  CheckIterator('castle-data:/extrusion_empty_spine_concave.x3dv');
  CheckIterator('castle-data:/extrusion_empty_spine_smooth.x3dv');

  // This once failed to be read with FPC 3.1.1
  CheckIterator('castle-data:/spine/escape_from_the_universe_boss/boss.json');

  // This once failed to be read, as the Spine has DefaultSkin = nil
  CheckIterator('castle-data:/spine/empty_spine.json');

  // This once failed with access violation because TClippingAttachment.BuildNodes didn't assign Material
  CheckIterator('castle-data:/spine/clip_region/skeleton.json');
end;

procedure TTestSceneCore.TestFind;
var
  Scene: TCastleSceneCore;
begin
  if not CanCatchExceptions then
  begin
    AbortTest;
    Exit;
  end;

  Scene := TCastleSceneCore.Create(nil);
  try
    try
      Scene.Node('Left');
      Fail('Should fail with EX3DNotFound');
    except on EX3DNotFound do ; end;

    try
      Scene.Field('Left', 'translation');
      Fail('Should fail with EX3DNotFound');
    except on EX3DNotFound do ; end;

    try
      Scene.Event('Left', 'addChildren');
      Fail('Should fail with EX3DNotFound');
    except on EX3DNotFound do ; end;

    Scene.URL := 'castle-data:/switches_and_transforms_2.x3dv';
    Scene.Node('Left');
    Scene.Field('Left', 'translation');
    Scene.Event('Left', 'addChildren');

    try
      Scene.Node('Blah');
      Fail('Should fail with EX3DNotFound');
    except on EX3DNotFound do ; end;

    try
      Scene.Field('Blah', 'translation');
      Fail('Should fail with EX3DNotFound');
    except on EX3DNotFound do ; end;

    try
      Scene.Event('Blah', 'addChildren');
      Fail('Should fail with EX3DNotFound');
    except on EX3DNotFound do ; end;

    try
      Scene.Field('Left', 'blah');
      Fail('Should fail with EX3DNotFound');
    except on EX3DNotFound do ; end;

    try
      Scene.Event('Left', 'blah');
      Fail('Should fail with EX3DNotFound');
    except on EX3DNotFound do ; end;
  finally FreeAndNil(Scene) end;
end;

function TTestSceneCore.SearchingForDescriptionCallback(Node: TX3DNode): Pointer;
begin
  if (Node is TAbstractViewpointNode) and
     (TAbstractViewpointNode(Node).SmartDescription = SearchingForDescription) then
    Result := Node else
    Result := nil;
end;

procedure TTestSceneCore.TestViewpointBillboardTricky;
{ Unfortunately, it cannot reproduce bug #38 for some reason...
  Probably it misses something that triggers it interactively. }
var
  Scene: TCastleScene;

  function FindViewpointByDescription(const Description: string): TAbstractViewpointNode;
  begin
    SearchingForDescription := Description;
    AssertTrue(Scene.RootNode <> nil);
    Result := TAbstractViewpointNode(
      Scene.RootNode.SearchNodes({$ifdef FPC}@{$endif}SearchingForDescriptionCallback, true));
    AssertTrue(Result <> nil);
  end;

var
  Viewpoint: TAbstractViewpointNode;
  Viewport: TCastleViewport;
  FakeRemoveMe: TRemoveType;
begin
  Viewport := TCastleSceneManager.Create(nil);
  try
    Viewport.FullSize := true;
    Viewport.AutoCamera := true;
    Scene := TCastleScene.Create(nil);
    try
      Scene.URL := 'castle-data:/city_from_bugreport_38.x3dv';
      Scene.ProcessEvents := true;
      Scene.PreciseCollisions := true;
      Viewport.Items.Add(Scene);
      Viewport.Items.MainScene := Scene;

      Scene.InternalCameraChanged;
      FakeRemoveMe := rtNone;
      Scene.Update(1, FakeRemoveMe);

      Viewpoint := FindViewpointByDescription('City plan');
      Viewpoint.Bound := true;

      Scene.InternalCameraChanged;
      FakeRemoveMe := rtNone;
      Scene.Update(1, FakeRemoveMe);
    finally FreeAndNil(Scene) end;
  finally FreeAndNil(Viewport) end;
end;

procedure TTestSceneCore.TestManifold;
var
  Scene: TCastleSceneCore;
  ManifoldEdges, BorderEdges: Cardinal;
begin
  Scene := TCastleSceneCore.Create(nil);
  try
    Scene.URL := 'castle-data:/shadow_volumes_tests/should_be_manifold.x3d';
    Scene.EdgesCount(ManifoldEdges, BorderEdges);
    AssertEquals(0, BorderEdges);
    AssertEquals(210, ManifoldEdges);
  finally FreeAndNil(Scene) end;
end;

type
  ENodeMultipleTimes = class(Exception);

procedure TTestSceneCore.NodeMultipleTimesWarning(const Category, S: string);
begin
  if Pos('is already part of another TCastleScene instance', S) <> 0 then
    raise ENodeMultipleTimes.Create('We want this warning, good: ' + S)
  else
    raise Exception.Create('Some invalid warning: ' + S);
end;

procedure TTestSceneCore.TestMultipleScenesOneNodeIncorrect;

{ Deliberately do something incorrect: place the same TX3DRootNode
  in multiple TCastleScene instances.
  Check that we make a warning about it. }

var
  Node: TX3DRootNode;
  Scene1, Scene2: TCastleScene;
begin
  if not CanCatchExceptions then
  begin
    AbortTest;
    Exit;
  end;

  ApplicationProperties.OnWarning.Add({$ifdef FPC}@{$endif}NodeMultipleTimesWarning);
  try
    try
      Node := nil;
      Scene1 := nil;
      Scene2 := nil;
      try
        Node := LoadNode('castle-data:/game/scene.x3d');
        Scene1 := TCastleScene.Create(nil);
        Scene2 := TCastleScene.Create(nil);
        Scene1.Load(Node, false);
        Scene2.Load(Node, false);
        raise Exception.Create('We should not get here, expected ENodeMultipleTimes on the way');
      finally
        FreeAndNil(Scene1);
        FreeAndNil(Scene2);
        // Note: you must free Node after freeing Scene1,2
        FreeAndNil(Node);
      end;
    except
      on ENodeMultipleTimes do ; { good, silence this for the sake of test }
    end;
  finally
    ApplicationProperties.OnWarning.Remove({$ifdef FPC}@{$endif}NodeMultipleTimesWarning);
  end;
end;

procedure TTestSceneCore.TestMultipleScenesOneNodeCorrect;
var
  Node: TX3DRootNode;
  Scene1, Scene2, SceneTemplate: TCastleScene;
begin
  { When using InternalNodesReadOnly (no longer available),
    it is allowed to have the same TX3DRootNode reused: }
  (*

  Node := nil;
  Scene1 := nil;
  Scene2 := nil;
  try
    Node := LoadNode('castle-data:/game/scene.x3d');
    Scene1 := TCastleScene.Create(nil);
    Scene1.InternalNodesReadOnly := true;
    Scene2 := TCastleScene.Create(nil);
    Scene2.InternalNodesReadOnly := true;
    Scene1.Load(Node, false);
    Scene2.Load(Node, false);
  finally
    FreeAndNil(Scene1);
    FreeAndNil(Scene2);
    // Note: you must free Node after freeing Scene1,2
    FreeAndNil(Node);
  end;
  *)

  // Using DeepCopy you can also share node, without InternalNodesReadOnly

  Node := nil;
  Scene1 := nil;
  Scene2 := nil;
  try
    Node := LoadNode('castle-data:/game/scene.x3d');
    Scene1 := TCastleScene.Create(nil);
    Scene2 := TCastleScene.Create(nil);
    Scene1.Load(Node.DeepCopy as TX3DRootNode, true);
    Scene2.Load(Node.DeepCopy as TX3DRootNode, true);
  finally
    FreeAndNil(Node);
    FreeAndNil(Scene1);
    FreeAndNil(Scene2);
  end;

  // Using Clone you can also share node, without InternalNodesReadOnly

  SceneTemplate := nil;
  Scene1 := nil;
  Scene2 := nil;
  try
    SceneTemplate := TCastleScene.Create(nil);
    SceneTemplate.Load('castle-data:/game/scene.x3d');
    Scene1 := SceneTemplate.Clone(nil);
    Scene2 := SceneTemplate.Clone(nil);
  finally
    FreeAndNil(SceneTemplate);
    FreeAndNil(Scene1);
    FreeAndNil(Scene2);
  end;
end;

procedure TTestSceneCore.TestSpineUtf8Names;
var
  Scene: TCastleScene;
begin
  ApplicationProperties.OnWarning.Add({$ifdef FPC}@{$endif}OnWarningRaiseException);
  try
    Scene := TCastleScene.Create(nil);
    try
      Scene.Load('castle-data:/spine/uhholy_chapter_one_end/skeleton.json');
      Scene.Load('castle-data:/spine/unholy_transition/phone.json');
    finally FreeAndNil(Scene) end;
  finally
    ApplicationProperties.OnWarning.Remove({$ifdef FPC}@{$endif}OnWarningRaiseException);
  end;
end;

procedure TTestSceneCore.TestSpineUtf8Escapes;

{ Test that Spine JSON is read as UTF-8, both when the file has
  literal UTF-8 characters and when it uses \uXXXX escape sequences.

  The tested data file has 2 animations, with names that differ only
  by an ASCII prefix ("literal-" and "escaped-"):
  one has the non-ASCII characters written literally (as UTF-8 bytes),
  the other using \uXXXX escapes (so that part of the file is pure ASCII).
  Both must result in exactly the CastleTestUtils.SampleText,
  which has the expected characters hardcoded (as UTF-8 bytes)
  in the Pascal source.

  Note: The sample text ends with a character outside of BMP
  (U+1F600, written as a surrogate pair "\uD83D\uDE00" in JSON),
  as this is the most tricky case. }

const
  LiteralPrefix = 'literal-';
  EscapedPrefix = 'escaped-';
var
  Scene: TCastleScene;
  I: Integer;
  AnimName, FromLiteral, FromEscaped: String;
begin
  Scene := TCastleScene.Create(nil);
  try
    Scene.Load('castle-data:/spine/utf8_escapes.json');

    FromLiteral := '';
    FromEscaped := '';
    for I := 0 to Scene.AnimationsList.Count - 1 do
    begin
      AnimName := Scene.AnimationsList[I];
      if IsPrefix(LiteralPrefix, AnimName, false) then
        FromLiteral := SEnding(AnimName, Length(LiteralPrefix) + 1)
      else
      if IsPrefix(EscapedPrefix, AnimName, false) then
        FromEscaped := SEnding(AnimName, Length(EscapedPrefix) + 1);
    end;

    { Both animations were found, so both names were read. }
    AssertTrue(FromLiteral <> '');
    AssertTrue(FromEscaped <> '');

    { Both the literal and the escaped form must result
      in the expected characters. }
    AssertEquals(SampleText, FromLiteral);
    AssertEquals(SampleText, FromEscaped);
  finally FreeAndNil(Scene) end;
end;

procedure TTestSceneCore.TestAnimsInSwitch;
var
  Scene: TCastleScene;
  Anims: TStrings;
begin
  Scene := TCastleScene.Create(nil);
  try
    Scene.Load('castle-data:/animation_under_switch/both.x3dv');
    Anims := Scene.AnimationsList;
    AssertTrue(Anims.IndexOf('Attack') <> -1);
    AssertTrue(Anims.IndexOf('Damaged') <> -1);
    AssertTrue(Anims.IndexOf('flying') <> -1);
    AssertTrue(Anims.IndexOf('flying_left') <> -1);
  finally FreeAndNil(Scene) end;
end;

procedure TTestSceneCore.TestLoadGzipped;

  procedure TestSphere(const Url: String);
  var
    Scene: TCastleScene;
    Shape: TShapeNode;
    Sphere: TSphereNode;
  begin
    Scene := TCastleScene.Create(nil);
    try
      Scene.Load(Url);
      AssertEquals(1, Scene.RootNode.FdChildren.Count);
      AssertTrue(Scene.RootNode.FdChildren[0] is TShapeNode);
      Shape := Scene.RootNode.FdChildren[0] as TShapeNode;
      AssertTrue(Shape.Geometry is TSphereNode);
      Sphere := Shape.Geometry as TSphereNode;
      { Special epsilon necessary to pass test on Raspberry Pi (Linux/Arm). }
      AssertSameValue(123.456, Sphere.Radius, 0.0001);
    finally FreeAndNil(Scene) end;
  end;

begin
  {$ifdef WASI} // TODO: web: it fails with "EZlibError: Compression stream seek error"
  AbortTest;
  Exit;
  {$endif}

  TestSphere('castle-data:/gzipped_x3d/sphere.wrl');
  TestSphere('castle-data:/gzipped_x3d/sphere.wrl.gz');
  TestSphere('castle-data:/gzipped_x3d/sphere.wrz');
  TestSphere('castle-data:/gzipped_x3d/sphere.x3d');
  TestSphere('castle-data:/gzipped_x3d/sphere.x3d.gz');
  TestSphere('castle-data:/gzipped_x3d/sphere.x3dv');
  TestSphere('castle-data:/gzipped_x3d/sphere.x3dv.gz');
  TestSphere('castle-data:/gzipped_x3d/sphere.x3dvz');
  TestSphere('castle-data:/gzipped_x3d/sphere.x3dz');
  TestSphere('castle-data:/gzipped_x3d/sphere_normal_extension_but_gzipped.wrl');
  TestSphere('castle-data:/gzipped_x3d/sphere_normal_extension_but_gzipped.x3dv');
end;

procedure TTestSceneCore.OnWarningFlag(const Category, S: string);
begin
  WarningFlag := true;
end;

procedure TTestSceneCore.LoadSceneRequireWarning(const Scene: TCastleSceneCore; const Url: String);
begin
  ApplicationProperties.OnWarning.Add({$ifdef FPC}@{$endif}OnWarningFlag);
  try
    WarningFlag := false;
    Scene.Load(Url);
    if not WarningFlag then
      Fail(Format('Expected to get some warning during loading of "%s"',
        [UriDisplay(Url)]));
  finally
    ApplicationProperties.OnWarning.Remove({$ifdef FPC}@{$endif}OnWarningFlag);
  end;
end;

procedure TTestSceneCore.TestStarlingAndAnchors;
var
  Scene: TCastleScene;
begin
  Scene := TCastleScene.Create(nil);
  try
    Scene.Load('castle-data:/sprite-sheets/starling_kenney_robot/character_robot_sheet.starling-xml');
    AssertEquals(45, Scene.AnimationsList.Count);
    AssertEquals(-1, Scene.AnimationsList.IndexOf('walk'));
  finally FreeAndNil(Scene) end;

  Scene := TCastleScene.Create(nil);
  try
    Scene.Load('castle-data:/sprite-sheets/starling_kenney_robot/character_robot_sheet.starling-xml#anim-naming:strict-underscore');
    AssertEquals(45, Scene.AnimationsList.Count);
    AssertEquals(-1, Scene.AnimationsList.IndexOf('walk'));
  finally FreeAndNil(Scene) end;

  Scene := TCastleScene.Create(nil);
  try
    Scene.Load('castle-data:/sprite-sheets/starling_kenney_robot/character_robot_sheet.starling-xml#fps:10,anim-naming:strict-underscore');
    AssertEquals(45, Scene.AnimationsList.Count);
    AssertEquals(-1, Scene.AnimationsList.IndexOf('walk'));
  finally FreeAndNil(Scene) end;

  Scene := TCastleScene.Create(nil);
  try
    Scene.Load('castle-data:/sprite-sheets/starling_kenney_robot/character_robot_sheet.starling-xml#anim-naming:trailing-number');
    AssertEquals(31, Scene.AnimationsList.Count);
    AssertTrue(-1 <> Scene.AnimationsList.IndexOf('walk'));
  finally FreeAndNil(Scene) end;

  Scene := TCastleScene.Create(nil);
  try
    Scene.Load('castle-data:/sprite-sheets/starling_kenney_robot/character_robot_sheet.starling-xml#fps:10,anim-naming:trailing-number');
    AssertEquals(31, Scene.AnimationsList.Count);
    AssertTrue(-1 <> Scene.AnimationsList.IndexOf('walk'));
  finally FreeAndNil(Scene) end;

  Scene := TCastleScene.Create(nil);
  try
    LoadSceneRequireWarning(Scene, 'castle-data:/sprite-sheets/starling_kenney_robot/character_robot_sheet.starling-xml#invalid-anchor,fps:10,anim-naming:trailing-number');
  finally FreeAndNil(Scene) end;

  Scene := TCastleScene.Create(nil);
  try
    LoadSceneRequireWarning(Scene, 'castle-data:/sprite-sheets/starling_kenney_robot/character_robot_sheet.starling-xml#invalid-anchor:blahblah,fps:10,anim-naming:trailing-number');
  finally FreeAndNil(Scene) end;

  Scene := TCastleScene.Create(nil);
  try
    LoadSceneRequireWarning(Scene, 'castle-data:/sprite-sheets/starling_kenney_robot/character_robot_sheet.starling-xml#fps:10,anim-naming:invalid-name');
  finally FreeAndNil(Scene) end;
end;

procedure TTestSceneCore.TestCocos;
var
  Scene: TCastleScene;
begin
  Scene := TCastleScene.Create(nil);
  try
    Scene.Load('castle-data:/sprite-sheets/cocos2d_wolf/wolf.plist');
    AssertEquals(4, Scene.AnimationsList.Count);
    AssertTrue(-1 <> Scene.AnimationsList.IndexOf('walk'));
  finally FreeAndNil(Scene) end;

  Scene := TCastleScene.Create(nil);
  try
    Scene.Load('castle-data:/sprite-sheets/cocos2d_wolf/wolf.plist#fps:10');
    AssertEquals(4, Scene.AnimationsList.Count);
    AssertTrue(-1 <> Scene.AnimationsList.IndexOf('walk'));
  finally FreeAndNil(Scene) end;

  Scene := TCastleScene.Create(nil);
  try
    LoadSceneRequireWarning(Scene, 'castle-data:/sprite-sheets/cocos2d_wolf/wolf.plist#fps:10,anim-naming:trailing-number');
    AssertEquals(4, Scene.AnimationsList.Count);
    AssertTrue(-1 <> Scene.AnimationsList.IndexOf('walk'));
  finally FreeAndNil(Scene) end;
end;

procedure TTestSceneCore.TestImageAsNode;
var
  Scene: TCastleScene;
begin
  Scene := TCastleScene.Create(nil);
  try
    Scene.Load('castle-data:/sprite-sheets/cocos2d_wolf/wolf.png');
    AssertEquals(0, Scene.AnimationsList.Count);
  finally FreeAndNil(Scene) end;

  Scene := TCastleScene.Create(nil);
  try
    Scene.Load('castle-data:/sprite-sheets/cocos2d_wolf/wolf.png#left:100,bottom:100,width:256,height:256');
    AssertEquals(0, Scene.AnimationsList.Count);
  finally FreeAndNil(Scene) end;
end;

procedure TTestSceneCore.TestPlayStopAnim;
var
  Scene: TCastleScene;
begin
  Scene := TCastleScene.Create(nil);
  try
    Scene.ProcessEvents := true;
    Scene.Load('castle-data:/spine/escape_from_the_universe_boss/boss.json');
    Scene.Exists := false; // doesn't matter for animation playing

    Scene.PlayAnimation('flying', true);
    AssertTrue(Scene.CurrentAnimation <> nil);
    AssertEquals('flying', Scene.CurrentAnimation.X3DName);

    Scene.StopAnimation;
    AssertTrue(Scene.CurrentAnimation = nil);
  finally FreeAndNil(Scene) end;
end;

procedure TTestSceneCore.TestFontStyleChanges;
var
  FontStyleNode: TFontStyleNode;
  TextNode: TTextNode;
  TextShape: TShapeNode;
  RootNode: TX3DRootNode;
  Scene: TCastleScene;
  Box: TBox3D;
begin
  FontStyleNode := TFontStyleNode.Create;

  TextNode := TTextNode.CreateWithShape(TextShape);
  TextNode.FontStyle := FontStyleNode;
  TextNode.SetString(['one line of text']);

  RootNode := TX3DRootNode.Create;
  RootNode.AddChildren(TextShape);

  Scene := TCastleScene.Create(nil);
  try
    // Scene.ProcessEvents := true; // this should work even without process events, TCastleText depends on it
    Scene.Load(RootNode, true);

    Box := Scene.BoundingBox;
    //Writeln(Box.ToString);
    AssertSameValue(1, Box.Size.Y);

    FontStyleNode.Size := 10;
    Box := Scene.BoundingBox;
    //Writeln(Box.ToString);
    AssertSameValue(10, Box.Size.Y);

    FontStyleNode.Size := 100;
    Box := Scene.BoundingBox;
    //Writeln(Box.ToString);
    AssertSameValue(100, Box.Size.Y);

  finally FreeAndNil(Scene) end;
end;

procedure TTestSceneCore.TestUnassociate;
var
  Box: TCastleBox;
begin
  ApplicationProperties.OnWarning.Add({$ifdef FPC}@{$endif}OnWarningRaiseException);
  try
    Box := TCastleBox.Create(nil);
    try
      Box.Material := pmUnlit;
      Box.Material := pmPhysical;
    finally FreeAndNil(Box) end;
  finally
    ApplicationProperties.OnWarning.Remove({$ifdef FPC}@{$endif}OnWarningRaiseException);
  end;
end;

procedure TTestSceneCore.TestUnassociate2;
var
  Shape: TShapeNode;
  NewMaterial: TMaterialNode;
  Scene: TCastleScene;
begin
  ApplicationProperties.OnWarning.Add({$ifdef FPC}@{$endif}OnWarningRaiseException);
  try
    Scene := TCastleScene.Create(nil);
    try
      Scene.Load('castle-data:/test_for_material_change.x3dv');
      Scene.PreciseCollisions := true;
      Scene.ProcessEvents := true;

      Shape := Scene.Node('MyShape') as TShapeNode;

      NewMaterial := TMaterialNode.Create;
      NewMaterial.Scene := Scene;
      NewMaterial.DiffuseColor := Vector3(0, 1, 1);
      Shape.Material := NewMaterial; // using deprecated Shape.Material, TestUnassociate3 will test undeprecated way
    finally FreeAndNil(Scene) end;
  finally
    ApplicationProperties.OnWarning.Remove({$ifdef FPC}@{$endif}OnWarningRaiseException);
  end;
end;

procedure TTestSceneCore.TestUnassociate3;
var
  Shape: TShapeNode;
  Appearance: TAppearanceNode;
  NewMaterial: TMaterialNode;
  Scene: TCastleScene;
begin
  ApplicationProperties.OnWarning.Add({$ifdef FPC}@{$endif}OnWarningRaiseException);
  try
    Scene := TCastleScene.Create(nil);
    try
      Scene.Load('castle-data:/test_for_material_change.x3dv');
      Scene.PreciseCollisions := true;
      Scene.ProcessEvents := true;

      Shape := Scene.Node('MyShape') as TShapeNode;

      NewMaterial := TMaterialNode.Create;
      NewMaterial.Scene := Scene;
      NewMaterial.DiffuseColor := Vector3(0, 1, 1);

      Appearance := TAppearanceNode.Create;
      Appearance.Material := NewMaterial;

      Shape.Appearance := Appearance;
    finally FreeAndNil(Scene) end;
  finally
    ApplicationProperties.OnWarning.Remove({$ifdef FPC}@{$endif}OnWarningRaiseException);
  end;
end;

procedure TTestSceneCore.TestUnassociateChangeMaterialOneLeft;
var
  RootNode: TX3DRootNode;
  Shape1, Shape2: TShapeNode;
  OldMaterial: TMaterialNode;
  NewMaterial: TUnlitMaterialNode;
  Scene: TCastleScene;
begin
  ApplicationProperties.OnWarning.Add({$ifdef FPC}@{$endif}OnWarningRaiseException);
  try
    Scene := TCastleScene.Create(nil);
    try
      RootNode := TX3DRootNode.Create;

      OldMaterial := TMaterialNode.Create;

      Shape1 := TShapeNode.Create;
      Shape1.Material := OldMaterial; // will also auto-create Shape.Appearance, OK
      Shape1.Geometry := TBoxNode.Create; // anything non-nil, otherwise it's ignored in Scene.Shapes tree
      RootNode.AddChildren(Shape1);

      Shape2 := TShapeNode.Create;
      Shape2.Geometry := TBoxNode.Create; // anything non-nil, otherwise it's ignored in Scene.Shapes tree
      Shape2.Material := OldMaterial; // will also auto-create Shape.Appearance, OK
      RootNode.AddChildren(Shape2);

      Scene.Load(RootNode, true);
      Scene.PreciseCollisions := true;
      Scene.ProcessEvents := true;

      NewMaterial := TUnlitMaterialNode.Create;

      AssertTrue(OldMaterial.Scene <> nil);
      AssertTrue(NewMaterial.Scene = nil);
      AssertEquals(2, TShapeTree.AssociatedShapesCount(OldMaterial));
      AssertEquals(0, TShapeTree.AssociatedShapesCount(NewMaterial));
      AssertEquals(1, TShapeTree.AssociatedShapesCount(Shape1.Appearance));
      AssertEquals(1, TShapeTree.AssociatedShapesCount(Shape2.Appearance));

      // NewMaterial.Scene := Scene; // should work with and without this
      Shape1.Material := NewMaterial; // but leave Shape2 unchanged

      AssertEquals(1, TShapeTree.AssociatedShapesCount(OldMaterial));
      AssertEquals(1, TShapeTree.AssociatedShapesCount(NewMaterial));
      AssertEquals(1, TShapeTree.AssociatedShapesCount(Shape1.Appearance));
      AssertEquals(1, TShapeTree.AssociatedShapesCount(Shape2.Appearance));
    finally FreeAndNil(Scene) end;
  finally
    ApplicationProperties.OnWarning.Remove({$ifdef FPC}@{$endif}OnWarningRaiseException);
  end;
end;

procedure TTestSceneCore.TestUnassociateChangeMaterialSharedAppearance;
var
  RootNode: TX3DRootNode;
  Shape1, Shape2: TShapeNode;
  OldMaterial: TMaterialNode;
  NewMaterial: TUnlitMaterialNode;
  SharedAppearance: TAppearanceNode;
  Scene: TCastleScene;
begin
  ApplicationProperties.OnWarning.Add({$ifdef FPC}@{$endif}OnWarningRaiseException);
  try
    Scene := TCastleScene.Create(nil);
    try
      RootNode := TX3DRootNode.Create;

      OldMaterial := TMaterialNode.Create;
      OldMaterial.KeepExistingBegin; // otherwise it would be destroyed by assigning other node

      SharedAppearance := TAppearanceNode.Create;
      SharedAppearance.Material := OldMaterial;

      Shape1 := TShapeNode.Create;
      Shape1.Appearance := SharedAppearance;
      Shape1.Geometry := TBoxNode.Create; // anything non-nil, otherwise it's ignored in Scene.Shapes tree
      RootNode.AddChildren(Shape1);

      Shape2 := TShapeNode.Create;
      Shape2.Appearance := SharedAppearance;
      Shape2.Geometry := TBoxNode.Create; // anything non-nil, otherwise it's ignored in Scene.Shapes tree
      RootNode.AddChildren(Shape2);

      Scene.Load(RootNode, true);
      Scene.PreciseCollisions := true;
      Scene.ProcessEvents := true;

      NewMaterial := TUnlitMaterialNode.Create;

      AssertTrue(SharedAppearance.Scene <> nil);
      AssertTrue(OldMaterial.Scene <> nil);
      AssertTrue(NewMaterial.Scene = nil);
      AssertEquals(2, TShapeTree.AssociatedShapesCount(SharedAppearance));
      AssertEquals(2, TShapeTree.AssociatedShapesCount(OldMaterial));
      AssertEquals(0, TShapeTree.AssociatedShapesCount(NewMaterial));

      // NewMaterial.Scene := Scene; // should work with and without this
      Shape1.Material := NewMaterial; // equivalent to SharedAppearance.Material := NewMaterial;
      //SharedAppearance.Material := NewMaterial;

      AssertEquals(2, TShapeTree.AssociatedShapesCount(SharedAppearance));
      AssertEquals(0, TShapeTree.AssociatedShapesCount(OldMaterial));
      AssertEquals(2, TShapeTree.AssociatedShapesCount(NewMaterial));

      // OldMaterial now unused
      OldMaterial.KeepExistingEnd;
      FreeIfUnusedAndNil(OldMaterial);
      AssertTrue(OldMaterial = nil);
    finally FreeAndNil(Scene) end;
  finally
    ApplicationProperties.OnWarning.Remove({$ifdef FPC}@{$endif}OnWarningRaiseException);
  end;
end;

procedure TTestSceneCore.TestUnassociateChangeAppearance;
var
  RootNode: TX3DRootNode;
  Shape1, Shape2: TShapeNode;
  OldAppearance: TAppearanceNode;
  NewAppearance: TAppearanceNode;
  Scene: TCastleScene;
begin
  ApplicationProperties.OnWarning.Add({$ifdef FPC}@{$endif}OnWarningRaiseException);
  try
    Scene := TCastleScene.Create(nil);
    try
      RootNode := TX3DRootNode.Create;

      OldAppearance := TAppearanceNode.Create;
      OldAppearance.Material := TMaterialNode.Create;

      NewAppearance := TAppearanceNode.Create;
      NewAppearance.Material := TMaterialNode.Create;

      Shape1 := TShapeNode.Create;
      Shape1.Appearance := OldAppearance;
      Shape1.Geometry := TBoxNode.Create; // anything non-nil, otherwise it's ignored in Scene.Shapes tree
      RootNode.AddChildren(Shape1);

      Shape2 := TShapeNode.Create;
      Shape2.Appearance := OldAppearance;
      Shape2.Geometry := TBoxNode.Create; // anything non-nil, otherwise it's ignored in Scene.Shapes tree
      RootNode.AddChildren(Shape2);

      Scene.Load(RootNode, true);
      Scene.PreciseCollisions := true;
      Scene.ProcessEvents := true;

      AssertTrue(OldAppearance.Scene <> nil);
      AssertTrue(NewAppearance.Scene = nil);
      AssertEquals(2, TShapeTree.AssociatedShapesCount(OldAppearance));
      AssertEquals(0, TShapeTree.AssociatedShapesCount(NewAppearance));
      AssertEquals(2, TShapeTree.AssociatedShapesCount(OldAppearance.Material));
      AssertEquals(0, TShapeTree.AssociatedShapesCount(NewAppearance.Material));

      Shape1.Appearance := NewAppearance; // but leave Shape2 unchanged

      AssertEquals(1, TShapeTree.AssociatedShapesCount(OldAppearance));
      AssertEquals(1, TShapeTree.AssociatedShapesCount(NewAppearance));
      AssertEquals(1, TShapeTree.AssociatedShapesCount(OldAppearance.Material));
      AssertEquals(1, TShapeTree.AssociatedShapesCount(NewAppearance.Material));
    finally FreeAndNil(Scene) end;
  finally
    ApplicationProperties.OnWarning.Remove({$ifdef FPC}@{$endif}OnWarningRaiseException);
  end;
end;

type
  { Testcase from https://forum.castle-engine.io/t/warning-calling-tglsceneshape-unassociatenode/713 }
  TMyClass = class(TCastleAbstractPrimitive)
  private
    FGeometry: TIndexedTriangleSetNode;
    FCoordinate: TCoordinateNode;
    FTextureCoordinate: TTextureCoordinateNode;
  public
    constructor Create(AOwner: TComponent); override;
  end;

constructor TMyClass.Create(AOwner: TComponent);
begin
  inherited;
  Texture := 'castle-data:/images/no_alpha.png';
  Material := pmUnlit;
  FGeometry := TIndexedTriangleSetNode.Create;
  FCoordinate := TCoordinateNode.Create;
  FTextureCoordinate := TTextureCoordinateNode.Create;
  FGeometry.Coord := FCoordinate;
  ShapeNode.Geometry := FGeometry;
  FCoordinate.SetPoint([
    Vector3(0  ,   0, 0),
    Vector3(100,   0, 0),
    Vector3(100, 100, 0),
    Vector3(0  , 100, 0),
    Vector3(0  ,   0, 0),
    Vector3(100, 100, 0)
  ]);
  FTextureCoordinate.SetPoint([
    Vector2(0, 0),
    Vector2(1, 0),
    Vector2(1, 1),
    Vector2(0, 1),
    Vector2(0, 0),
    Vector2(1, 1)
  ]);
  FGeometry.SetIndex([0, 1, 2, 3, 4, 5]);
  FGeometry.TexCoord := FTextureCoordinate;
end;

procedure TTestSceneCore.TestUnassociateAbstractPrimitive;
var
  MyObject: TMyClass;
begin
  ApplicationProperties.OnWarning.Add({$ifdef FPC}@{$endif}OnWarningRaiseException);
  try
    MyObject := TMyClass.Create(nil);
    try
    finally FreeAndNil(MyObject) end;
  finally
    ApplicationProperties.OnWarning.Remove({$ifdef FPC}@{$endif}OnWarningRaiseException);
  end;
end;

procedure TTestSceneCore.TestUnassociateAbstractPrimitiveSimplified;
var
  Scene: TCastleScene;
  ShapeNode: TShapeNode;
  RootNode: TX3DRootNode;
  Geometry: TIndexedTriangleSetNode;
  TextureCoordinate: TTextureCoordinateNode;
begin
  ApplicationProperties.OnWarning.Add({$ifdef FPC}@{$endif}OnWarningRaiseException);
  try
    Scene := TCastleScene.Create(nil);
    try
      ShapeNode := TShapeNode.Create;
      RootNode := TX3DRootNode.Create;
      RootNode.AddChildren(ShapeNode);
      Scene.Load(RootNode, true);

      Geometry := TIndexedTriangleSetNode.Create;
      TextureCoordinate := TTextureCoordinateNode.Create;
      ShapeNode.Geometry := Geometry;
      Geometry.TexCoord := TextureCoordinate;
    finally FreeAndNil(Scene) end
  finally
    ApplicationProperties.OnWarning.Remove({$ifdef FPC}@{$endif}OnWarningRaiseException);
  end;
end;

procedure TTestSceneCore.TestNonGenericNode;
var
  Mat: TPhysicalMaterialNode;
  Appearance: TAppearanceNode;
  Shape: TShapeNode;
  Box: TBoxNode;
  Switch: TSwitchNode;
  RootNode: TX3DRootNode;
  Scene: TCastleSceneCore;
begin
  Mat := TPhysicalMaterialNode.Create('Foo');
  Mat.BaseColor := RedRGB;

  Appearance := TAppearanceNode.Create('Foo');
  Appearance.Material := Mat;

  Box := TBoxNode.CreateWithShape(Shape);
  Box.X3DName := 'Foo';
  Box.Size := Vector3(1, 2, 3);
  Shape.X3DName := 'Foo';
  Shape.Appearance := Appearance;

  Switch := TSwitchNode.Create;
  Switch.WhichChoice := -1; // Shape is inactive, but it doesn't matter for Find
  Switch.AddChildren(Shape);

  RootNode := TX3DRootNode.Create;
  RootNode.AddChildren(Switch);

  Scene := TCastleSceneCore.Create(nil);
  try
    Scene.Load(RootNode, true);

    AssertTrue(Scene.Node(TX3DNode, 'Foo') <> nil); // undefined which node it will be

    AssertTrue((Scene.Node(TPhysicalMaterialNode, 'Foo') as TPhysicalMaterialNode) <> nil);
    AssertVectorEquals(RedRGB, (Scene.Node(TPhysicalMaterialNode, 'Foo') as TPhysicalMaterialNode).BaseColor);

    AssertTrue((Scene.Node(TBoxNode, 'Foo') as TBoxNode) <> nil);
    AssertVectorEquals(Vector3(1, 2, 3), (Scene.Node(TBoxNode, 'Foo') as TBoxNode).Size);
  finally FreeAndNil(Scene) end;
end;

{$ifdef GENERIC_METHODS}

procedure TTestSceneCore.TestGenericNode;
var
  Mat: TPhysicalMaterialNode;
  Appearance: TAppearanceNode;
  Shape: TShapeNode;
  Box: TBoxNode;
  Switch: TSwitchNode;
  RootNode: TX3DRootNode;
  Scene: TCastleSceneCore;
begin
  Mat := TPhysicalMaterialNode.Create('Foo');
  Mat.BaseColor := RedRGB;

  Appearance := TAppearanceNode.Create('Foo');
  Appearance.Material := Mat;

  Box := TBoxNode.CreateWithShape(Shape);
  Box.X3DName := 'Foo';
  Box.Size := Vector3(1, 2, 3);
  Shape.X3DName := 'Foo';
  Shape.Appearance := Appearance;

  Switch := TSwitchNode.Create;
  Switch.WhichChoice := -1; // Shape is inactive, but it doesn't matter for Find
  Switch.AddChildren(Shape);

  RootNode := TX3DRootNode.Create;
  RootNode.AddChildren(Switch);

  Scene := TCastleSceneCore.Create(nil);
  try
    Scene.Load(RootNode, true);

    AssertTrue(Scene.{$ifdef FPC}specialize{$endif} Node<TX3DNode>('Foo') <> nil); // undefined which node it will be

    AssertTrue(Scene.{$ifdef FPC}specialize{$endif} Node<TPhysicalMaterialNode>('Foo') <> nil);
    AssertVectorEquals(RedRGB, Scene.{$ifdef FPC}specialize{$endif} Node<TPhysicalMaterialNode>('Foo').BaseColor);

    AssertTrue(Scene.{$ifdef FPC}specialize{$endif} Node<TBoxNode>('Foo') <> nil);
    AssertVectorEquals(Vector3(1, 2, 3), Scene.{$ifdef FPC}specialize{$endif} Node<TBoxNode>('Foo').Size);
  finally FreeAndNil(Scene) end;
end;

{$endif GENERIC_METHODS}

procedure TTestSceneCore.TestNonGenericNodeAndFindNodeOptions;
var
  Mat: TPhysicalMaterialNode;
  Appearance: TAppearanceNode;
  Shape: TShapeNode;
  Box: TBoxNode;
  Switch: TSwitchNode;
  RootNode: TX3DRootNode;
  Scene: TCastleSceneCore;
begin
  Mat := TPhysicalMaterialNode.Create('M');
  Mat.BaseColor := RedRGB;

  Appearance := TAppearanceNode.Create('A');
  Appearance.Material := Mat;

  Box := TBoxNode.CreateWithShape(Shape);
  Box.X3DName := 'B';
  Box.Size := Vector3(1, 2, 3);
  Shape.X3DName := 'S';
  Shape.Appearance := Appearance;

  Switch := TSwitchNode.Create;
  Switch.WhichChoice := -1; // Shape is inactive, but it doesn't matter for Find
  Switch.AddChildren(Shape);

  RootNode := TX3DRootNode.Create;
  RootNode.AddChildren(Switch);

  Scene := TCastleSceneCore.Create(nil);
  try
    { Test with Scene.RootNode = nil }
    AssertTrue(Scene.RootNode = nil);

    if CanCatchExceptions then
    try
      Scene.Node(TX3DNode, 'Foo');
      Fail('This should have raised exception');
    except on E: EX3DNotFound do { valid response }; end;

    AssertTrue(Scene.Node(TX3DNode, 'Foo', [fnNilOnMissing]) = nil);

    { Test with Scene.RootNode <> nil }
    Scene.Load(RootNode, true);
    AssertTrue(Scene.RootNode <> nil);

    if CanCatchExceptions then
    try
      Scene.Node(TX3DNode, 'Foo');
      Fail('This should have raised exception');
    except on E: EX3DNotFound do { valid response }; end;

    AssertTrue(Scene.Node(TX3DNode, 'Foo', [fnNilOnMissing]) = nil);

    if CanCatchExceptions then
    try
      Scene.RootNode.FindNode(TX3DNode, 'Foo');
      Fail('This should have raised exception');
    except on E: EX3DNotFound do { valid response }; end;

    AssertTrue(Scene.RootNode.FindNode(TX3DNode, 'Foo', [fnNilOnMissing]) = nil);

    { Test fnOnlyActive: box is only in active subgraph }
    if CanCatchExceptions then
    try
      Scene.RootNode.FindNode(TBoxNode, 'B', [fnOnlyActive]);
      Fail('This should have raised exception');
    except on E: EX3DNotFound do { valid response }; end;

    AssertTrue(Scene.RootNode.FindNode(TBoxNode, 'B', [fnOnlyActive, fnNilOnMissing]) = nil);
    AssertTrue(Scene.RootNode.FindNode(TBoxNode, 'B', []) <> nil);
    AssertTrue(Scene.RootNode.FindNode(TBoxNode, 'B', [fnNilOnMissing]) <> nil);
  finally FreeAndNil(Scene) end;
end;

procedure TTestSceneCore.TestGeometryNodesInShape;
var
  Scene: TCastleSceneCore;
begin
  Scene := TCastleSceneCore.Create(nil);
  try
    Scene.Url := 'castle-data:/geometry_not_in_shape.x3dv';
  finally FreeAndNil(Scene) end;
end;

procedure TTestSceneCore.TestExposedTransforms;

{ See also what testcase from https://github.com/castle-engine/castle-engine/issues/600
  is doing. }

var
  Scene: TCastleSceneCore;
  T1, T2: TCastleTransform;
begin
  Scene := TCastleSceneCore.Create(nil);
  try
    Scene.Load('castle-data:/exposed_transforms_names.x3dv');

    T1 := TCastleTransform.Create(nil);
    T1.Name := 'MyBoneName_123';
    Scene.Add(T1);

    T2 := TCastleTransform.Create(nil);
    // Pascal component names must match bone names, but with invalid chars -> underscores
    T2.Name := 'MyBoneName_with_spaces';
    Scene.Add(T2);

    AssertEquals(2, Scene.Count);

    Scene.ExposeTransforms.AddStrings([
      'MyBoneName_123',
      // here we provide the bone name, not the Pascal component name, so spaces are OK
      'MyBoneName with spaces'
    ]);

    // Make sure TCastleSceneCore.ExposeTransformsChange didn't create any new components
    AssertEquals(2, Scene.Count);
  finally
    FreeAndNil(Scene);
    FreeAndNil(T1);
    FreeAndNil(T2);
  end;
end;

(* InternalNodesReadOnly no longer available,
  it was very cumbersome to implement.
  Sharing nodes is just not possible across scenes now.

procedure TTestSceneCore.TestInternalNodesReadOnly;
var
  RootNode: TX3DRootNode;
  SomeShape: TShapeNode;
  SomeGeometry: TSphereNode;
  SceneNormal, SceneReadOnly: TCastleSceneCore;
begin
  // create simple X3D nodes graph
  RootNode := TX3DRootNode.Create;
  SomeGeometry := TSphereNode.Create;
  SomeShape := TShapeNode.Create;
  SomeShape.Geometry := SomeGeometry;
  RootNode.AddChildren(SomeShape);

  AssertTrue(RootNode.Scene = nil);
  AssertTrue(SomeGeometry.Scene = nil);
  AssertTrue(SomeShape.Scene = nil);

  SceneNormal := TCastleSceneCore.Create(nil);
  try
    SceneNormal.Load(RootNode, true);
    SceneNormal.ProcessEvents := true;

    AssertTrue(RootNode.Scene = SceneNormal);
    AssertTrue(SomeGeometry.Scene = SceneNormal);
    AssertTrue(SomeShape.Scene = SceneNormal);

    SceneReadOnly := TCastleSceneCore.Create(nil);
    SceneReadOnly.InternalNodesReadOnly := true;
    SceneReadOnly.Load(RootNode, true);

    // nodes are still associated with SceneNormal, not SceneReadOnly
    AssertTrue(RootNode.Scene = SceneNormal);
    AssertTrue(SomeGeometry.Scene = SceneNormal);
    AssertTrue(SomeShape.Scene = SceneNormal);

    FreeAndNil(SceneReadOnly);

    // nodes are still associated with SceneNormal, not SceneReadOnly. not nil
    AssertTrue(RootNode.Scene = SceneNormal);
    AssertTrue(SomeGeometry.Scene = SceneNormal);
    AssertTrue(SomeShape.Scene = SceneNormal);
  finally
    FreeAndNil(SceneNormal);
  end;

  AssertTrue(RootNode.Scene = nil);
  AssertTrue(SomeGeometry.Scene = nil);
  AssertTrue(SomeShape.Scene = nil);
end;
*)

procedure TTestSceneCore.TestValidScene;

  procedure CheckScene(const Url: String);
  var
    Scene: TCastleSceneCore;
  begin
    Scene := TCastleSceneCore.Create(nil);
    try
      try
        Scene.Load(Url);
        Scene.TrianglesCount;
        Scene.VerticesCount;
        Scene.BoundingBox;
      except
        on E: Exception do
        begin
          E.Message := E.Message + ' (TestValidScene with Url: ' + Url + ')';
          raise;
        end;
      end;
    finally FreeAndNil(Scene) end;
  end;

begin
  CheckScene('castle-data:/extrusion_empty_spine.x3dv');
  CheckScene('castle-data:/extrusion_empty_cross_section.x3dv');
  CheckScene('castle-data:/extrusion_empty_spine_concave.x3dv');
  CheckScene('castle-data:/extrusion_empty_spine_smooth.x3dv');
end;

procedure TTestSceneCore.TestInternalDetectedWholeSceneManifold;
var
  Scene: TCastleSceneCore;
  ManifoldEdges, BorderEdges: Cardinal;
  I: Integer;
begin
  Scene := TCastleSceneCore.Create(nil);
  try
    // shapes are not 2-manifold, but whole scene is
    Scene.Load('castle-data:/manifold_tests/manifold_not_shapes_but_scene.glb');
    Scene.EdgesCount(ManifoldEdges, BorderEdges);
    AssertTrue(0 <> BorderEdges);
    AssertTrue(0 <> ManifoldEdges);
    AssertTrue(Scene.InternalDetectedWholeSceneManifold);

    // each shape is 2-manifold, in this case InternalDetectedWholeSceneManifold=false
    Scene.Load('castle-data:/manifold_tests/manifold_shapes.glb');
    Scene.EdgesCount(ManifoldEdges, BorderEdges);
    AssertEquals(0, BorderEdges);
    AssertTrue(0 <> ManifoldEdges);
    AssertFalse(Scene.InternalDetectedWholeSceneManifold);

    // not manifold at all
    for I := 1 to 3 do
    begin
      Scene.Load('castle-data:/manifold_tests/not_manifold_' + IntToStr(I) + '.glb');
      Scene.EdgesCount(ManifoldEdges, BorderEdges);
      AssertTrue(0 <> BorderEdges);
      AssertTrue(0 <> ManifoldEdges);
      AssertFalse(Scene.InternalDetectedWholeSceneManifold);
    end;
  finally FreeAndNil(Scene) end;
end;

procedure TTestSceneCore.TestMaterialInfo;
var
  Scene: TCastleSceneCore;
  ShapesList: TShapeList;
begin
  Scene := TCastleSceneCore.Create(nil);
  try
    Scene.Load('castle-data:/test_material_info/no_texture.x3dv');
    AssertEquals(1, Scene.Shapes.ShapesCount(false, false, false));
    ShapesList := Scene.Shapes.TraverseList(false, false, false);
    AssertEquals(1, ShapesList.Count);

    AssertTrue(ShapesList[0].State.MaterialInfo <> nil);
    AssertVectorEquals(Vector3(1, 1, 0), ShapesList[0].State.MaterialInfo.MainColor);

    AssertTrue(ShapesList[0].State.MainTexture = nil);
  finally FreeAndNil(Scene) end;

  Scene := TCastleSceneCore.Create(nil);
  try
    Scene.Load('castle-data:/test_material_info/texture_in_appearance.x3dv');
    AssertEquals(1, Scene.Shapes.ShapesCount(false, false, false));
    ShapesList := Scene.Shapes.TraverseList(false, false, false);
    AssertEquals(1, ShapesList.Count);

    AssertTrue(ShapesList[0].State.MaterialInfo <> nil);
    AssertVectorEquals(Vector3(1, 1, 0), ShapesList[0].State.MaterialInfo.MainColor);

    AssertTrue(ShapesList[0].State.MainTexture <> nil);
    AssertTrue((ShapesList[0].State.MainTexture as TImageTextureNode).FdUrl.Count = 1);
    AssertTrue((ShapesList[0].State.MainTexture as TImageTextureNode).FdUrl.Items[0] = 'test_texture.png');
  finally FreeAndNil(Scene) end;


  Scene := TCastleSceneCore.Create(nil);
  try
    Scene.Load('castle-data:/test_material_info/texture_in_appearance_without_material.x3dv');
    AssertEquals(1, Scene.Shapes.ShapesCount(false, false, false));
    ShapesList := Scene.Shapes.TraverseList(false, false, false);
    AssertEquals(1, ShapesList.Count);

    AssertTrue(ShapesList[0].State.MaterialInfo <> nil);
    // no material node, but still MaterialInfo, with white color
    AssertVectorEquals(Vector3(1, 1, 1), ShapesList[0].State.MaterialInfo.MainColor);

    AssertTrue(ShapesList[0].State.MainTexture <> nil);
    AssertTrue((ShapesList[0].State.MainTexture as TImageTextureNode).FdUrl.Count = 1);
    AssertTrue((ShapesList[0].State.MainTexture as TImageTextureNode).FdUrl.Items[0] = 'test_texture.png');
  finally FreeAndNil(Scene) end;

  Scene := TCastleSceneCore.Create(nil);
  try
    Scene.Load('castle-data:/test_material_info/texture_in_physical_material.x3dv');
    AssertEquals(1, Scene.Shapes.ShapesCount(false, false, false));
    ShapesList := Scene.Shapes.TraverseList(false, false, false);
    AssertEquals(1, ShapesList.Count);

    AssertTrue(ShapesList[0].State.MaterialInfo <> nil);
    AssertVectorEquals(Vector3(1, 1, 0), ShapesList[0].State.MaterialInfo.MainColor);

    AssertTrue(ShapesList[0].State.MainTexture <> nil);
    AssertTrue((ShapesList[0].State.MainTexture as TImageTextureNode).FdUrl.Count = 1);
    AssertTrue((ShapesList[0].State.MainTexture as TImageTextureNode).FdUrl.Items[0] = 'test_texture_from_material.png');
  finally FreeAndNil(Scene) end;
end;

procedure TTestSceneCore.TestRadiusProjectionNearFromSizeOrNot;

  function LoadX3DClassicFromString(const FileContents: string): TX3DRootNode;
  var
    Stream: TStringStream;
  begin
    Stream := TStringStream.Create(FileContents);
    try
      Result := LoadNode(Stream, '', 'model/x3d+vrml');
    finally FreeAndNil(Stream) end;
  end;

  { Note: Scenes below are not part of any viewport (world), so we cannot use
    Scene.WorldBoundingBox (would raise ENotAddedToWorld).
    Scene.LocalBoundingBox is equal, as scene is not transformed. }

  { Test Scene.InternalUpdateCamera/Navigation. }
  procedure TestIgnoreSize(const Model: String; out Radius, ProjectionNear: Single);
  var
    Scene: TCastleSceneCore;
    Camera: TCastleCamera;
    Navigation: TCastleNavigation;
  begin
    Scene := TCastleSceneCore.Create(nil);
    try
      Camera := TCastleCamera.Create(Scene);
      Navigation := TCastleNavigation.Create(Scene);
      Scene.Load(LoadX3DClassicFromString(Model), true);
      Scene.InternalUpdateCamera(Camera, Scene.LocalBoundingBox, false, false);
      Scene.InternalUpdateNavigation(Navigation);
      Radius := Navigation.Radius;
      ProjectionNear := Camera.ProjectionNear;
    finally FreeAndNil(Scene) end;
  end;

  { Test Scene.RadiusProjectionNearFromSize. }
  procedure TestSize(const Model: String; out Radius, ProjectionNear: Single);
  var
    Scene: TCastleSceneCore;
    Camera: TCastleCamera;
    Navigation: TCastleNavigation;
  begin
    Scene := TCastleSceneCore.Create(nil);
    try
      Camera := TCastleCamera.Create(Scene);
      Navigation := TCastleNavigation.Create(Scene);
      Scene.Load(LoadX3DClassicFromString(Model), true);
      Scene.RadiusProjectionNearFromSize(Scene.LocalBoundingBox, Camera, Navigation);
      Radius := Navigation.Radius;
      ProjectionNear := Camera.ProjectionNear;
    finally FreeAndNil(Scene) end;
  end;

const
  { Copy of WorldBoxSizeToRadius from TCastleSceneCore.RadiusProjectionNearFromSize. }
  WorldBoxSizeToRadius = 0.005;
  BoxSize = 123456;
  Epsilon = 0.001;

  Model_Nothing =
    '#X3D V4.0 utf8' + NL +
    'PROFILE Interchange' + NL +
    'Shape { geometry Box { size 123456 123456 123456 } }';

  Model_EmptyViewpoint =
    '#X3D V4.0 utf8' + NL +
    'PROFILE Interchange' + NL +
    'Viewpoint {}' + NL + // no Viewpoint.nearDistance, so it affects nothing
    'Shape { geometry Box { size 123456 123456 123456 } }';

  Model_ViewpointNearDistance =
    '#X3D V4.0 utf8' + NL +
    'PROFILE Interchange' + NL +
    'Viewpoint { nearDistance 666 }' + NL +
    'Shape { geometry Box { size 123456 123456 123456 } }';

  Model_NavigationInfoLargeRadius =
    '#X3D V4.0 utf8' + NL +
    'PROFILE Interchange' + NL +
    // avatarSize affects radius, but does not make projection near larger,
    // to not cause clipping by adding NavigationInfo.
    'NavigationInfo {}' + NL +
    'Shape { geometry Box { size 123456 123456 123456 } }';

  Model_NavigationInfoSmallRadius =
    '#X3D V4.0 utf8' + NL +
    'PROFILE Interchange' + NL +
    // avatarSize affects radius, and forces projection near to also be smaller.
    'NavigationInfo { avatarSize [0.01 1.6 0.75] }' + NL +
    'Shape { geometry Box { size 123456 123456 123456 } }';

var
  Radius, ProjectionNear: Single;
begin
  { No Viewpoint, no NavigationInfo,
    and using InternalUpdateCamera/Navigation so:
    - default radius (independent of size)
    - near plane left 0 (TCastleViewport.CalculateProjection would calculate it
      in real usage) }
  TestIgnoreSize(Model_Nothing, Radius, ProjectionNear);
  AssertSameValue(DefaultCameraRadius, Radius, Epsilon);
  AssertSameValue(0, ProjectionNear, Epsilon);

  { No Viewpoint, no NavigationInfo,
    and using RadiusProjectionNearFromSize so:
    - radius corresponds to size
    - near plane corresponds to size. }
  TestSize(Model_Nothing, Radius, ProjectionNear);
  AssertSameValue(BoxSize * WorldBoxSizeToRadius, Radius, Epsilon);
  AssertSameValue(BoxSize * WorldBoxSizeToRadius * RadiusToProjectionNear, ProjectionNear, Epsilon);

  { Viewpoint without nearDistance changes nothing. }
  TestIgnoreSize(Model_EmptyViewpoint, Radius, ProjectionNear);
  AssertSameValue(DefaultCameraRadius, Radius, Epsilon);
  AssertSameValue(0, ProjectionNear, Epsilon);

  TestSize(Model_EmptyViewpoint, Radius, ProjectionNear);
  AssertSameValue(BoxSize * WorldBoxSizeToRadius, Radius, Epsilon);
  AssertSameValue(BoxSize * WorldBoxSizeToRadius * RadiusToProjectionNear, ProjectionNear, Epsilon);

  { Viewpoint.nearDistance determines projection near,
    radius is not affected by it. }
  TestIgnoreSize(Model_ViewpointNearDistance, Radius, ProjectionNear);
  AssertSameValue(DefaultCameraRadius, Radius, Epsilon);
  AssertSameValue(666, ProjectionNear, Epsilon);

  TestSize(Model_ViewpointNearDistance, Radius, ProjectionNear);
  AssertSameValue(BoxSize * WorldBoxSizeToRadius, Radius, Epsilon);
  AssertSameValue(666, ProjectionNear, Epsilon);

  { NavigationInfo with default avatarSize (radius 0.25) determines radius,
    but projection near is capped by DefaultCameraRadius,
    regardless of using RadiusProjectionNearFromSize. }
  TestIgnoreSize(Model_NavigationInfoLargeRadius, Radius, ProjectionNear);
  AssertSameValue(0.25, Radius, Epsilon);
  AssertSameValue(DefaultCameraRadius * RadiusToProjectionNear, ProjectionNear, Epsilon);

  TestSize(Model_NavigationInfoLargeRadius, Radius, ProjectionNear);
  AssertSameValue(0.25, Radius, Epsilon);
  AssertSameValue(DefaultCameraRadius * RadiusToProjectionNear, ProjectionNear, Epsilon);

  { NavigationInfo with small avatarSize determines radius and projection near,
    regardless of using RadiusProjectionNearFromSize. }
  TestIgnoreSize(Model_NavigationInfoSmallRadius, Radius, ProjectionNear);
  AssertSameValue(0.01, Radius, Epsilon);
  AssertSameValue(0.01 * RadiusToProjectionNear, ProjectionNear, Epsilon);

  TestSize(Model_NavigationInfoSmallRadius, Radius, ProjectionNear);
  AssertSameValue(0.01, Radius, Epsilon);
  AssertSameValue(0.01 * RadiusToProjectionNear, ProjectionNear, Epsilon);
end;

procedure TTestSceneCore.TestTransformChangeThenChangedAll;

  function NewBoxShape: TShapeNode;
  begin
    Result := TShapeNode.Create;
    Result.Geometry := TBoxNode.Create;
  end;

var
  Scene: TCastleScene;
  Root: TX3DRootNode;
  Transform: TTransformNode;
  I: Integer;
begin
  { Changing a Transform node schedules its TShapeTreeTransform in
    TransformationDirty. When ChangedAll happens before the next
    FinishTransformationChanges (here: a node is added to the scene),
    the shape tree is freed, and TransformationDirty must not keep
    the freed instances.

    Without the fix, FinishTransformationChanges (called by IncreaseTime)
    used freed memory. It shows as EInvalidCast or EAccessViolation
    when the tests are compiled with heaptrc (-gh), which fills freed memory,
    otherwise it may corrupt the heap silently. }

  Root := TX3DRootNode.Create;
  Transform := TTransformNode.Create;
  Transform.AddChildren(NewBoxShape);
  Root.AddChildren(Transform);

  Scene := TCastleScene.Create(nil);
  try
    Scene.Load(Root, true);
    for I := 1 to 100 do
    begin
      Transform.Translation := Vector3(I, 0, 0);
      Root.AddChildren(NewBoxShape);
      Scene.IncreaseTime(0.1);
    end;
    { The transformation is applied, in the new shape tree.
      The moved box spans X in [99, 101], the 100 boxes at the origin [-1, 1]. }
    AssertSameValue(101, Scene.BoundingBox.Data[1].X, 0.01);
    AssertSameValue(-1, Scene.BoundingBox.Data[0].X, 0.01);
  finally
    FreeAndNil(Scene);
  end;
end;

procedure TTestSceneCore.TestIsBoundRouteDuringChangedAll;
var
  Scene: TCastleScene;
  Root: TX3DRootNode;
  First, Content: TGroupNode;
  Viewpoint: TViewpointNode;
  Shape: TShapeNode;
begin
  { ChangedAll binds the first Viewpoint (PushIfEmpty during traversing).
    The isBound event is routed to Content.visible, and changing it
    causes ScheduleChangedAll.

    Without the fix, isBound was sent immediately, in the middle of
    traversing, so a nested ChangedAll freed the Shapes tree
    that the outer ChangedAll was still building (it next traverses Content).
    Like TestTransformChangeThenChangedAll, this is reliably visible
    when the tests are compiled with heaptrc (-gh).

    Note that Viewpoint is added after loading.
    During the 1st ChangedAll (from Load), nodes do not have
    TX3DNode.Scene assigned yet during traversing,
    so changing Content.visible would not reach the scene. }

  Root := TX3DRootNode.Create;

  First := TGroupNode.Create;
  Root.AddChildren(First);

  Shape := TShapeNode.Create;
  Shape.Geometry := TBoxNode.Create;
  Content := TGroupNode.Create;
  Content.Visible := false;
  Content.AddChildren(Shape);
  Root.AddChildren(Content);

  Scene := TCastleScene.Create(nil);
  try
    Scene.Load(Root, true);
    AssertTrue(Scene.ViewpointStack.Top = nil);
    AssertEquals(0, Scene.Shapes.TraverseList(true, true).Count);

    Viewpoint := TViewpointNode.Create;
    Root.AddRoute(Viewpoint.EventIsBound, Content.FdVisible);
    { Causes ChangedAll, that binds Viewpoint. }
    First.AddChildren(Viewpoint);

    AssertTrue(Scene.ViewpointStack.Top = Viewpoint);
    AssertTrue(Content.Visible);
    AssertEquals(1, Scene.Shapes.TraverseList(true, true).Count);
  finally
    FreeAndNil(Scene);
  end;
end;

procedure TTestSceneCore.TestMorphTargets;

  procedure AssertWeights(const MorphTargets: TMorphTargetsNode;
    const Expected0, Expected1: Single);
  begin
    AssertEquals(2, MorphTargets.FdWeights.Items.Count);
    AssertSameValue(Expected0, MorphTargets.FdWeights.Items[0], 0.001);
    AssertSameValue(Expected1, MorphTargets.FdWeights.Items[1], 0.001);
  end;

var
  Scene: TCastleSceneCore;
  MorphTargets: TMorphTargetsNode;
  Interpolator: TCoordinateInterpolator1DNode;
  Geometry: TIndexedTriangleSetNode;
begin
  ApplicationProperties.OnWarning.Add({$ifdef FPC}@{$endif}OnWarningRaiseException);
  try
    Scene := TCastleSceneCore.Create(nil);
    try
      Scene.Load('castle-data:/morph_targets.x3dv');
      Scene.ProcessEvents := true;

      Geometry := (Scene.RootNode.FdChildren[0] as TShapeNode).Geometry as TIndexedTriangleSetNode;
      MorphTargets := Scene.Node(TMorphTargetsNode, '_1') as TMorphTargetsNode;
      Interpolator := Scene.Node(TCoordinateInterpolator1DNode, 'WeightsInterpolator') as TCoordinateInterpolator1DNode;

      AssertTrue(Geometry.Targets = MorphTargets);
      AssertEquals(2, MorphTargets.FdTargets.Count);
      AssertTrue(MorphTargets.FdTargets[0] is TMorphTargetNode);
      AssertEquals(1, TMorphTargetNode(MorphTargets.FdTargets[0]).FdDisplacements.Count);
      AssertTrue(TMorphTargetNode(MorphTargets.FdTargets[0]).FdDisplacements[0] is TCoordinateNode);
      AssertWeights(MorphTargets, 0.5, 0.5);

      // keyValue has 2 values per key, these should be routed to MorphTargets.weights
      Interpolator.EventSet_fraction.Send(0, Scene.NextEventTime);
      AssertWeights(MorphTargets, 0, 0);
      Interpolator.EventSet_fraction.Send(0.375, Scene.NextEventTime);
      AssertWeights(MorphTargets, 0.5, 1);
      Interpolator.EventSet_fraction.Send(0.75, Scene.NextEventTime);
      AssertWeights(MorphTargets, 1, 0);
      Interpolator.EventSet_fraction.Send(1, Scene.NextEventTime);
      AssertWeights(MorphTargets, 0, 0);
    finally FreeAndNil(Scene) end;
  finally
    ApplicationProperties.OnWarning.Remove({$ifdef FPC}@{$endif}OnWarningRaiseException);
  end;
end;

{ Create viewport with Scene as MainScene and AutoCamera,
  so that camera follows the viewpoint bound in Scene,
  like in castle-model-viewer. Scene is owned by the viewport. }
function CreateViewportWithMainScene(out Scene: TCastleScene): TCastleViewport;
begin
  Result := TCastleViewport.Create(nil);
  Scene := TCastleScene.Create(Result);
  Scene.ProcessEvents := true;
  Result.Items.Add(Scene);
  {$warnings off} // using deprecated AutoCamera and MainScene, castle-model-viewer relies on them
  Result.AutoCamera := true;
  Result.Items.MainScene := Scene;
  {$warnings on}
end;

procedure TTestSceneCore.TestLoadViewpointImmediate;
var
  Viewport: TCastleViewport;
  Scene: TCastleScene;
  RemoveMe: TRemoveType;
begin
  { Note: Our test models have explictly NavigationInfo.transitionType = LINEAR,
    (though this is the default anyway for NavigationInfo
    and it is also used when no NavigationInfo is defined)
    so viewpoint changes are animated unless Load makes them immediate. }

  Viewport := CreateViewportWithMainScene(Scene);
  try
    { Load into empty scene. }
    Scene.Load('castle-data:/viewpoint_immediate/first.x3dv');
    AssertFalse(Viewport.Camera.Animation);
    AssertVectorEquals(Vector3(0, 0, 5), Viewport.Camera.Translation);

    { Load into scene that already has a bound viewpoint,
      like opening a new file in castle-model-viewer. }
    Scene.Load('castle-data:/viewpoint_immediate/second.x3dv');
    AssertFalse(Viewport.Camera.Animation);
    AssertVectorEquals(Vector3(0, 0, 10), Viewport.Camera.Translation);

    { Binding a viewpoint later (not from Load) is animated.
      This checks that Load did not leave transitions disabled.
      It also checks that this test can detect animated transitions at all. }
    (Scene.Node(TViewpointNode, 'SecondViewpoint') as TViewpointNode).Bound := true;
    AssertTrue(Viewport.Camera.Animation);
    AssertVectorEquals(Vector3(0, 0, 10), Viewport.Camera.Translation);

    RemoveMe := rtNone;
    Viewport.Camera.Update(2, RemoveMe); // longer than NavigationInfo.transitionTime
    AssertFalse(Viewport.Camera.Animation);
    AssertVectorEquals(Vector3(0, 0, 20), Viewport.Camera.Translation);
  finally FreeAndNil(Viewport) end;
end;

procedure TTestSceneCore.TestReloadKeepsCamera;
var
  Viewport: TCastleViewport;
  Scene: TCastleScene;
  RemoveMe: TRemoveType;
  Pos, Dir, Up: TVector3;
begin
  Viewport := CreateViewportWithMainScene(Scene);
  try
    Scene.Load('castle-data:/viewpoint_immediate/second.x3dv');

    { User moves camera away from the viewpoint. }
    Viewport.Camera.SetWorldView(
      Vector3(1, 2, 3), Vector3(1, 0, 0), Vector3(0, 1, 0));

    { Reopen, like castle-model-viewer does:
      save camera, load the same file again, restore camera. }
    Viewport.Camera.GetWorldView(Pos, Dir, Up);
    Scene.Load('castle-data:/viewpoint_immediate/second.x3dv');
    AssertFalse(Viewport.Camera.Animation);
    AssertVectorEquals(Vector3(0, 0, 10), Viewport.Camera.Translation);
    Viewport.Camera.SetWorldView(Pos, Dir, Up);

    { Time passes. If Load started an animated transition,
      it would now override the restored camera. }
    RemoveMe := rtNone;
    Viewport.Camera.Update(2, RemoveMe);
    AssertVectorEquals(Vector3(1, 2, 3), Viewport.Camera.Translation);
    AssertVectorEquals(Vector3(1, 0, 0), Viewport.Camera.Direction);
  finally FreeAndNil(Viewport) end;
end;

procedure TTestSceneCore.TestAnchorViewpointImmediate;
var
  Viewport: TCastleViewport;
  Scene: TCastleScene;
  Collision: TRayCollision;
begin
  { Raise exception on warnings, e.g. when Anchor cannot load the file
    or cannot find the viewpoint (TAnchorNode.LoadAnchor only makes
    warnings then). }
  ApplicationProperties.OnWarning.Add({$ifdef FPC}@{$endif}OnWarningRaiseException);
  try
    Viewport := CreateViewportWithMainScene(Scene);
    try
      { Necessary to have Triangle in TRayCollisionNode,
        and thus make pointing device sensors (like Anchor) work. }
      Scene.PreciseCollisions := true;
      Scene.Load('castle-data:/viewpoint_immediate/first.x3dv');
      AssertVectorEquals(Vector3(0, 0, 5), Viewport.Camera.Translation);

      { Click on the box inside Anchor with url "second.x3dv#SecondViewpoint". }
      Collision := Viewport.Items.WorldRay(Vector3(0, 0, 3), Vector3(0, 0, -1));
      try
        AssertTrue(Collision <> nil);
        AssertTrue(Collision.First.Item = Scene);
        AssertTrue(Collision.First.Triangle <> nil);
        AssertTrue(Scene.PointingDevicePress(Collision.First, Collision.Distance));
      finally FreeAndNil(Collision) end;

      { Anchor loaded second.x3dv and bound SecondViewpoint,
        not the first viewpoint in that file. }
      AssertTrue(Scene.ViewpointStack.Top <> nil);
      AssertEquals('SecondViewpoint', Scene.ViewpointStack.Top.X3DName);

      AssertFalse(Viewport.Camera.Animation);
      AssertVectorEquals(Vector3(0, 0, 20), Viewport.Camera.Translation);
    finally FreeAndNil(Viewport) end;
  finally
    ApplicationProperties.OnWarning.Remove({$ifdef FPC}@{$endif}OnWarningRaiseException);
  end;
end;

procedure TTestSceneCore.CycleEventReceive(
  const Event: TX3DEvent; const Value: TX3DField; const Time: TX3DTime);

  function FieldToString(const Field: TX3DField): String;
  begin
    if Field is TSFBool then
      Result := BoolToStr(TSFBool(Field).Value, true)
    else
    if Field is TSFInt32 then
      Result := IntToStr(TSFInt32(Field).Value)
    else
    if Field is TSFTime then
      Result := FormatDot('%.2f', [TSFTime(Field).Value])
    else
      raise Exception.CreateFmt('Unexpected field type %s', [Field.ClassName]);
  end;

begin
  CycleEventsLog.Add(
    (Event.ParentNode as TX3DNode).X3DName + '.' +
    Event.X3DName + '=' + FieldToString(Value));
end;

procedure TTestSceneCore.FractionReceive(
  const Event: TX3DEvent; const Value: TX3DField; const Time: TX3DTime);
begin
  LastFraction := (Value as TSFFloat).Value;
end;

procedure TTestSceneCore.TestTimeSensorCycleEvents;
var
  Scene: TCastleSceneCore;
  LoopSensor, OnceSensor, LateLoopSensor: TTimeSensorNode;

  procedure ObserveEvents(const Sensor: TTimeSensorNode);
  begin
    Sensor.EventIsActive.AddNotification({$ifdef FPC}@{$endif} CycleEventReceive);
    Sensor.EventCycleTime.AddNotification({$ifdef FPC}@{$endif} CycleEventReceive);
    Sensor.EventCycleCount.AddNotification({$ifdef FPC}@{$endif} CycleEventReceive);
    Sensor.EventCycleComplete.AddNotification({$ifdef FPC}@{$endif} CycleEventReceive);
    Sensor.EventCycleCompleteTime.AddNotification({$ifdef FPC}@{$endif} CycleEventReceive);
  end;

  { Events sent by given sensor (since last AssertEvents), separated by spaces. }
  function SensorEvents(const Sensor: TTimeSensorNode): String;
  var
    S, Prefix: String;
  begin
    Result := '';
    Prefix := Sensor.X3DName + '.';
    for S in CycleEventsLog do
      if IsPrefix(Prefix, S, false) then
        Result := SAppendPart(Result, ' ', PrefixRemove(Prefix, S, false));
  end;

  { Check events sent by each sensor (since last AssertEvents).
    We check events of each sensor separately,
    as order of processing sensors (relative to each other) doesn't matter. }
  procedure AssertEvents(const ExpectedLoop, ExpectedOnce, ExpectedLateLoop: String);
  begin
    AssertEquals(ExpectedLoop, SensorEvents(LoopSensor));
    AssertEquals(ExpectedOnce, SensorEvents(OnceSensor));
    AssertEquals(ExpectedLateLoop, SensorEvents(LateLoopSensor));
    CycleEventsLog.Clear;
  end;

begin
  CycleEventsLog := TStringList.Create;
  try
    Scene := TCastleSceneCore.Create(nil);
    try
      Scene.Load('castle-data:/time_sensor_cycle_events.x3dv');

      LoopSensor := Scene.Node(TTimeSensorNode, 'LoopSensor') as TTimeSensorNode;
      OnceSensor := Scene.Node(TTimeSensorNode, 'OnceSensor') as TTimeSensorNode;
      LateLoopSensor := Scene.Node(TTimeSensorNode, 'LateLoopSensor') as TTimeSensorNode;
      ObserveEvents(LoopSensor);
      ObserveEvents(OnceSensor);
      ObserveEvents(LateLoopSensor);
      OnceSensor.EventFraction_changed.AddNotification({$ifdef FPC}@{$endif} FractionReceive);

      Scene.ProcessEvents := true;
      { Start time at 10, so all sensors start now
        (LoopSensor, OnceSensor have startTime = 10,
        LateLoopSensor has startTime = 4.5).

        Note: We use time increase 0.7 below, so that the expected
        cycle boundaries are never close to the time values we pass. }
      Scene.ResetTime(10);

      { At start: isActive, cycleCount = 0, and cycleTime.
        For LateLoopSensor, cycleTime is the start of the current cycle
        (4.5 + 2 * 2 = 8.5),
        and it doesn't report cycles completed before it was active. }
      AssertEvents(
        'isActive=True cycleCount=0 cycleTime=10.00',
        'isActive=True cycleCount=0 cycleTime=10.00',
        'isActive=True cycleCount=0 cycleTime=8.50');

      { At each cycle end: cycleCount, cycleComplete, cycleCompleteTime,
        and only then (if looping) cycleTime of the next cycle.
        cycleCompleteTime and cycleTime are exact cycle boundaries,
        not the current time. }

      Scene.IncreaseTime(0.7); // time 10.7
      AssertEvents('', '',
        'cycleCount=1 cycleComplete=True cycleCompleteTime=10.50 cycleTime=10.50');

      Scene.IncreaseTime(0.7); // time 11.4
      AssertEvents('', '', '');

      Scene.IncreaseTime(0.7); // time 12.1
      AssertEvents(
        'cycleCount=1 cycleComplete=True cycleCompleteTime=12.00 cycleTime=12.00',
        '', '');

      Scene.IncreaseTime(0.7); // time 12.8
      AssertEvents('', '',
        'cycleCount=2 cycleComplete=True cycleCompleteTime=12.50 cycleTime=12.50');

      { Non-looping OnceSensor completes its cycle:
        cycleCount, cycleComplete, cycleCompleteTime are sent too,
        before isActive = FALSE. }
      LastFraction := -1;
      Scene.IncreaseTime(0.7); // time 13.5
      AssertEvents('',
        'cycleCount=1 cycleComplete=True cycleCompleteTime=13.00 isActive=False',
        '');
      { Last fraction_changed of non-looping sensor shows the end of animation. }
      AssertTrue(LastFraction >= 1);

      Scene.IncreaseTime(0.7); // time 14.2
      AssertEvents(
        'cycleCount=2 cycleComplete=True cycleCompleteTime=14.00 cycleTime=14.00',
        '', '');

      { Restart non-looping OnceSensor: cycleCount starts again from 0. }
      OnceSensor.StartTime := Scene.Time;
      AssertEvents('', 'isActive=True cycleCount=0 cycleTime=14.20', '');

      Scene.IncreaseTime(0.7); // time 14.9
      AssertEvents('', '',
        'cycleCount=3 cycleComplete=True cycleCompleteTime=14.50 cycleTime=14.50');

      Scene.IncreaseTime(0.7); // time 15.6
      AssertEvents('', '', '');

      Scene.IncreaseTime(0.7); // time 16.3
      AssertEvents(
        'cycleCount=3 cycleComplete=True cycleCompleteTime=16.00 cycleTime=16.00',
        '', '');

      Scene.IncreaseTime(0.7); // time 17.0
      AssertEvents('', '',
        'cycleCount=4 cycleComplete=True cycleCompleteTime=16.50 cycleTime=16.50');

      LastFraction := -1;
      Scene.IncreaseTime(0.7); // time 17.7
      AssertEvents('',
        'cycleCount=1 cycleComplete=True cycleCompleteTime=17.20 isActive=False',
        '');
      AssertTrue(LastFraction >= 1);

      { Nothing more from OnceSensor, it remains stopped. }
      Scene.IncreaseTime(0.7); // time 18.4
      AssertEvents(
        'cycleCount=4 cycleComplete=True cycleCompleteTime=18.00 cycleTime=18.00',
        '', '');

      { Large time increase crosses multiple cycles at once:
        events are sent once, cycleCount increases by the number of crossed cycles,
        cycleCompleteTime and cycleTime are at the last crossed cycle boundary. }
      Scene.IncreaseTime(5); // time 23.4
      AssertEvents(
        'cycleCount=6 cycleComplete=True cycleCompleteTime=22.00 cycleTime=22.00',
        '',
        'cycleCount=7 cycleComplete=True cycleCompleteTime=22.50 cycleTime=22.50');

      { Large time increase over the end of non-looping sensor:
        it completes only 1 cycle, at exact time of its end. }
      OnceSensor.StartTime := Scene.Time;
      AssertEvents('', 'isActive=True cycleCount=0 cycleTime=23.40', '');
      LastFraction := -1;
      Scene.IncreaseTime(10); // time 33.4
      AssertEvents(
        'cycleCount=11 cycleComplete=True cycleCompleteTime=32.00 cycleTime=32.00',
        'cycleCount=1 cycleComplete=True cycleCompleteTime=26.40 isActive=False',
        'cycleCount=12 cycleComplete=True cycleCompleteTime=32.50 cycleTime=32.50');
      AssertTrue(LastFraction >= 1);
    finally FreeAndNil(Scene) end;
  finally FreeAndNil(CycleEventsLog) end;
end;

initialization
  RegisterTest(TTestSceneCore);
end.
