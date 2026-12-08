// -*- compile-command: "./test_single_testcase.sh TTestX3DLoadGltf" -*-
{
  Copyright 2021-2025 Michalis Kamburelis.

  This file is part of "Castle Game Engine".

  "Castle Game Engine" is free software; see the file COPYING.md,
  included in this distribution, for details about the copyright.

  "Castle Game Engine" is distributed in the hope that it will be useful,
  but WITHOUT ANY WARRANTY; without even the implied warranty of
  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

  ----------------------------------------------------------------------------
}

{ Test X3DLoadInternalGltf unit. }
unit TestX3DLoadGltf;

interface

uses
  Classes, SysUtils, CastleTester;

type
  TTestX3DLoadGltf = class(TCastleTestCase)
  published
    procedure TestSaveLoadTransform;
    procedure TestSaveLoadPhysicalMaterial;
    procedure TestSaveLoadUnlitMaterial;
    procedure TestSaveLoadMesh;
    procedure TestSaveLoadLines;
    procedure TestSaveLoadQuads;
    procedure TestSaveShapeWithoutMesh;
    procedure TestRoundTripGltfFile;
    procedure TestDuplicateIdenticalSkins;
    procedure TestNonIdenticalSkins;
  end;

implementation

uses X3DLoad, X3DNodes, CastleVectors, X3DLoadInternalGltf, CastleUtils,
  CastleUriUtils;

{ Helper function to recursively find a TShapeNode in the node tree }
function FindShapeNode(const Node: TX3DNode): TShapeNode;
var
  I: Integer;
  Group: TAbstractGroupingNode;
  ChildResult: TShapeNode;
begin
  Result := nil;

  if Node is TShapeNode then
    Exit(TShapeNode(Node));

  if Node is TAbstractGroupingNode then
  begin
    Group := TAbstractGroupingNode(Node);
    for I := 0 to Group.FdChildren.Count - 1 do
    begin
      ChildResult := FindShapeNode(Group.FdChildren[I]);
      if ChildResult <> nil then
        Exit(ChildResult);
    end;
  end;
end;

{ Helper function to recursively find all TShapeNode in the node tree,
  in the traversal order. }
procedure FindShapeNodes(const Node: TX3DNode; const Shapes: TX3DNodeList);
var
  I: Integer;
  Group: TAbstractGroupingNode;
begin
  if Node is TShapeNode then
    Shapes.Add(Node)
  else
  if Node is TAbstractGroupingNode then
  begin
    Group := TAbstractGroupingNode(Node);
    for I := 0 to Group.FdChildren.Count - 1 do
      FindShapeNodes(Group.FdChildren[I], Shapes);
  end;
end;

{ Save Original to glTF (in memory), load it back. }
function SaveLoadGltf(const Original: TX3DRootNode): TX3DRootNode;
var
  Stream: TMemoryStream;
begin
  Stream := TMemoryStream.Create;
  try
    SaveNode(Original, Stream, 'model/gltf+json');
    Stream.Position := 0;
    Result := LoadNode(Stream, '', 'model/gltf+json');
  finally FreeAndNil(Stream) end;
end;

procedure TTestX3DLoadGltf.TestSaveLoadTransform;
var
  Original, Loaded: TX3DRootNode;
  Stream: TMemoryStream;
  Transform: TTransformNode;
  Shape: TShapeNode;
  Box: TBoxNode;
  Appearance: TAppearanceNode;
  Material: TPhysicalMaterialNode;
  LoadedTransform: TTransformNode;
begin
  Original := TX3DRootNode.Create;
  try
    // Create a transform with a simple box inside
    Transform := TTransformNode.Create('TestTransform');
    Transform.Translation := Vector3(1, 2, 3);
    Transform.Rotation := Vector4(0, 1, 0, Pi / 2);
    Transform.Scale := Vector3(2, 2, 2);

    Shape := TShapeNode.Create;
    Box := TBoxNode.Create;
    Shape.Geometry := Box;

    Appearance := TAppearanceNode.Create;
    Material := TPhysicalMaterialNode.Create;
    Material.BaseColor := Vector3(1, 0, 0);
    Appearance.Material := Material;
    Shape.Appearance := Appearance;

    Transform.AddChildren(Shape);
    Original.AddChildren(Transform);

    // Save to glTF
    Stream := TMemoryStream.Create;
    try
      SaveNode(Original, Stream, 'model/gltf+json');
      Stream.Position := 0;

      // Load back
      Loaded := LoadNode(Stream, '', 'model/gltf+json');
      try
        // Verify structure: should have at least one child
        AssertTrue('Loaded node should have children', Loaded.FdChildren.Count > 0);

        // Find the transform node
        // Account for the fact our save + load possibly wraps things in a group.
        if Loaded.FdChildren[0] is TTransformNode then
          LoadedTransform := TTransformNode(Loaded.FdChildren[0])
        else
        if (Loaded.FdChildren[0] is TGroupNode) and
           (TGroupNode(Loaded.FdChildren[0]).FdChildren.Count > 0) and
           (TGroupNode(Loaded.FdChildren[0]).FdChildren[0] is TTransformNode) then
          LoadedTransform := TTransformNode(TGroupNode(Loaded.FdChildren[0]).FdChildren[0])
        else
        begin
          Fail('Expected transform node in loaded scene');
          Exit;
        end;

        // Verify transform values (with some tolerance due to floating point)
        AssertVectorEquals(Vector3(1, 2, 3), LoadedTransform.Translation, 0.001);
        AssertVectorEquals(Vector3(2, 2, 2), LoadedTransform.Scale, 0.001);
        // Note: rotation comparison is tricky due to axis-angle/quaternion conversion
      finally
        FreeAndNil(Loaded);
      end;
    finally
      FreeAndNil(Stream);
    end;
  finally
    FreeAndNil(Original);
  end;
end;

procedure TTestX3DLoadGltf.TestSaveLoadPhysicalMaterial;
var
  Original, Loaded: TX3DRootNode;
  Stream: TMemoryStream;
  Shape: TShapeNode;
  Box: TBoxNode;
  Appearance: TAppearanceNode;
  Material: TPhysicalMaterialNode;
  LoadedMaterial: TPhysicalMaterialNode;
  LoadedShape: TShapeNode;
begin
  Original := TX3DRootNode.Create;
  try
    Shape := TShapeNode.Create;
    Box := TBoxNode.Create;
    Shape.Geometry := Box;

    Appearance := TAppearanceNode.Create;
    Material := TPhysicalMaterialNode.Create;
    Material.BaseColor := Vector3(0.8, 0.2, 0.1);
    Material.Metallic := 0.7;
    Material.Roughness := 0.3;
    Material.EmissiveColor := Vector3(0.1, 0.1, 0.0);
    Appearance.Material := Material;
    Shape.Appearance := Appearance;

    Original.AddChildren(Shape);

    // Save to glTF
    Stream := TMemoryStream.Create;
    try
      SaveNode(Original, Stream, 'model/gltf+json');
      Stream.Position := 0;

      // Load back
      Loaded := LoadNode(Stream, '', 'model/gltf+json');
      try
        // Find the shape with material (recursively)
        LoadedShape := FindShapeNode(Loaded);

        AssertTrue('Should find a shape node', LoadedShape <> nil);
        AssertTrue('Shape should have appearance', LoadedShape.Appearance <> nil);
        AssertTrue('Appearance should have material', LoadedShape.Appearance.Material <> nil);
        AssertTrue('Material should be TPhysicalMaterialNode',
          LoadedShape.Appearance.Material is TPhysicalMaterialNode);

        LoadedMaterial := TPhysicalMaterialNode(LoadedShape.Appearance.Material);

        // Verify material properties
        AssertVectorEquals(Vector3(0.8, 0.2, 0.1), LoadedMaterial.BaseColor, 0.01);
        AssertSameValue(0.7, LoadedMaterial.Metallic, 0.01);
        AssertSameValue(0.3, LoadedMaterial.Roughness, 0.01);
        AssertVectorEquals(Vector3(0.1, 0.1, 0.0), LoadedMaterial.EmissiveColor, 0.01);
      finally
        FreeAndNil(Loaded);
      end;
    finally
      FreeAndNil(Stream);
    end;
  finally
    FreeAndNil(Original);
  end;
end;

procedure TTestX3DLoadGltf.TestSaveLoadUnlitMaterial;
var
  Original, Loaded: TX3DRootNode;
  Stream: TMemoryStream;
  Shape: TShapeNode;
  Box: TBoxNode;
  Appearance: TAppearanceNode;
  Material: TUnlitMaterialNode;
  LoadedMaterial: TUnlitMaterialNode;
  LoadedShape: TShapeNode;
begin
  Original := TX3DRootNode.Create;
  try
    Shape := TShapeNode.Create;
    Box := TBoxNode.Create;
    Shape.Geometry := Box;

    Appearance := TAppearanceNode.Create;
    Material := TUnlitMaterialNode.Create;
    Material.EmissiveColor := Vector3(0.5, 0.8, 0.2);
    Appearance.Material := Material;
    Shape.Appearance := Appearance;

    Original.AddChildren(Shape);

    // Save to glTF
    Stream := TMemoryStream.Create;
    try
      SaveNode(Original, Stream, 'model/gltf+json');
      Stream.Position := 0;

      // Load back
      Loaded := LoadNode(Stream, '', 'model/gltf+json');
      try
        // Find the shape with material (recursively)
        LoadedShape := FindShapeNode(Loaded);

        AssertTrue('Should find a shape node', LoadedShape <> nil);
        AssertTrue('Shape should have appearance', LoadedShape.Appearance <> nil);
        AssertTrue('Appearance should have material', LoadedShape.Appearance.Material <> nil);
        AssertTrue('Material should be TUnlitMaterialNode',
          LoadedShape.Appearance.Material is TUnlitMaterialNode);

        LoadedMaterial := TUnlitMaterialNode(LoadedShape.Appearance.Material);

        // Verify material properties
        // Note: In unlit material, emissiveColor is stored as baseColor in glTF
        AssertVectorEquals(Vector3(0.5, 0.8, 0.2), LoadedMaterial.EmissiveColor, 0.01);
      finally
        FreeAndNil(Loaded);
      end;
    finally
      FreeAndNil(Stream);
    end;
  finally
    FreeAndNil(Original);
  end;
end;

procedure TTestX3DLoadGltf.TestSaveLoadMesh;
var
  Original, Loaded: TX3DRootNode;
  Stream: TMemoryStream;
  Shape: TShapeNode;
  TriSet: TIndexedTriangleSetNode;
  Coord: TCoordinateNode;
  Normal: TNormalNode;
  Appearance: TAppearanceNode;
  Material: TPhysicalMaterialNode;
  LoadedShape: TShapeNode;
  LoadedGeom: TAbstractGeometryNode;
begin
  Original := TX3DRootNode.Create;
  try
    Shape := TShapeNode.Create;

    // Create a simple triangle
    TriSet := TIndexedTriangleSetNode.Create;
    Coord := TCoordinateNode.Create;
    Coord.FdPoint.Items.Add(Vector3(0, 0, 0));
    Coord.FdPoint.Items.Add(Vector3(1, 0, 0));
    Coord.FdPoint.Items.Add(Vector3(0.5, 1, 0));
    TriSet.Coord := Coord;
    TriSet.FdIndex.Items.Add(0);
    TriSet.FdIndex.Items.Add(1);
    TriSet.FdIndex.Items.Add(2);

    Normal := TNormalNode.Create;
    Normal.FdVector.Items.Add(Vector3(0, 0, 1));
    Normal.FdVector.Items.Add(Vector3(0, 0, 1));
    Normal.FdVector.Items.Add(Vector3(0, 0, 1));
    TriSet.Normal := Normal;

    Shape.Geometry := TriSet;

    Appearance := TAppearanceNode.Create;
    Material := TPhysicalMaterialNode.Create;
    Material.BaseColor := Vector3(0, 1, 0);
    Appearance.Material := Material;
    Shape.Appearance := Appearance;

    Original.AddChildren(Shape);

    // Save to glTF
    Stream := TMemoryStream.Create;
    try
      SaveNode(Original, Stream, 'model/gltf+json');
      Stream.Position := 0;

      // Load back
      Loaded := LoadNode(Stream, '', 'model/gltf+json');
      try
        // Find the shape (recursively)
        LoadedShape := FindShapeNode(Loaded);

        AssertTrue('Should find a shape node', LoadedShape <> nil);
        AssertTrue('Shape should have geometry', LoadedShape.Geometry <> nil);

        LoadedGeom := LoadedShape.Geometry;

        // glTF loading creates TIndexedTriangleSetNode for triangles
        AssertTrue('Geometry should be triangle-based',
          (LoadedGeom is TIndexedTriangleSetNode) or (LoadedGeom is TTriangleSetNode));

        // Verify it has coordinates
        if LoadedGeom is TIndexedTriangleSetNode then
        begin
          AssertTrue('Should have coordinates',
            TIndexedTriangleSetNode(LoadedGeom).Coord <> nil);
          AssertEquals('Should have 3 vertices', 3,
            (TIndexedTriangleSetNode(LoadedGeom).Coord as TCoordinateNode).FdPoint.Count);
        end;
      finally
        FreeAndNil(Loaded);
      end;
    finally
      FreeAndNil(Stream);
    end;
  finally
    FreeAndNil(Original);
  end;
end;

procedure TTestX3DLoadGltf.TestSaveLoadLines;

  { Add shape with given Geometry and unlit material to Root. }
  procedure AddShape(const Root: TX3DRootNode; const Geometry: TAbstractGeometryNode);
  var
    Shape: TShapeNode;
    Appearance: TAppearanceNode;
    Material: TUnlitMaterialNode;
  begin
    Shape := TShapeNode.Create;
    Shape.Geometry := Geometry;
    Appearance := TAppearanceNode.Create;
    Material := TUnlitMaterialNode.Create;
    Material.EmissiveColor := Vector3(1, 1, 0);
    Appearance.Material := Material;
    Shape.Appearance := Appearance;
    Root.AddChildren(Shape);
  end;

  { Assert that Shape has IndexedLineSet with given segments
    (pairs of vertex indexes). }
  procedure AssertLines(const Shape: TX3DNode; const Segments: array of Int32;
    const ExpectedVertexCount: Integer);
  var
    LineSet: TIndexedLineSetNode;
    I: Integer;
  begin
    AssertTrue((Shape as TShapeNode).Geometry is TIndexedLineSetNode);
    LineSet := TShapeNode(Shape).Geometry as TIndexedLineSetNode;
    AssertTrue(LineSet.Mode = lmPair);
    AssertEquals(ExpectedVertexCount, (LineSet.Coord as TCoordinateNode).FdPoint.Count);
    AssertEquals(Length(Segments), LineSet.FdCoordIndex.Count);
    for I := 0 to High(Segments) do
      AssertEquals(Segments[I], LineSet.FdCoordIndex.Items[I]);
  end;

var
  Original, Loaded: TX3DRootNode;
  LineSet: TLineSetNode;
  IndexedLineSet: TIndexedLineSetNode;
  Coord: TCoordinateNode;
  Shapes: TX3DNodeList;
begin
  Original := TX3DRootNode.Create;
  try
    // LineSet with 2 strips: 2 vertexes, then 3 vertexes
    LineSet := TLineSetNode.Create;
    Coord := TCoordinateNode.Create;
    Coord.SetPoint([
      Vector3(0, 0, 0), Vector3(1, 0, 0),
      Vector3(0, 1, 0), Vector3(1, 1, 0), Vector3(2, 1, 0)
    ]);
    LineSet.Coord := Coord;
    LineSet.SetVertexCount([2, 3]);
    AddShape(Original, LineSet);

    // LineSet with lmPair mode, vertexCount ignored, last unmatched vertex ignored
    LineSet := TLineSetNode.Create;
    Coord := TCoordinateNode.Create;
    Coord.SetPoint([
      Vector3(0, 0, 0), Vector3(1, 0, 0),
      Vector3(0, 1, 0), Vector3(1, 1, 0), Vector3(2, 1, 0)
    ]);
    LineSet.Coord := Coord;
    LineSet.Mode := lmPair;
    AddShape(Original, LineSet);

    // IndexedLineSet with a loop (closed polyline) and a strip
    IndexedLineSet := TIndexedLineSetNode.Create;
    Coord := TCoordinateNode.Create;
    Coord.SetPoint([
      Vector3(0, 0, 0), Vector3(1, 0, 0), Vector3(0, 1, 0), Vector3(5, 5, 5)
    ]);
    IndexedLineSet.Coord := Coord;
    IndexedLineSet.SetCoordIndex([0, 1, 2, -1, 3, 0]);
    IndexedLineSet.Mode := lmLoop;
    AddShape(Original, IndexedLineSet);

    Loaded := SaveLoadGltf(Original);
    try
      Shapes := TX3DNodeList.Create(false);
      try
        FindShapeNodes(Loaded, Shapes);
        AssertEquals(3, Shapes.Count);
        AssertLines(Shapes[0], [0, 1, 2, 3, 3, 4], 5);
        AssertLines(Shapes[1], [0, 1, 2, 3], 5);
        // loop 0-1-2 is closed, strip 3-0 has only 2 vertexes so it's not closed
        AssertLines(Shapes[2], [0, 1, 1, 2, 2, 0, 3, 0], 4);
        AssertVectorEquals(Vector3(1, 1, 0),
          ((Shapes[0] as TShapeNode).Appearance.Material as TUnlitMaterialNode).EmissiveColor);
      finally FreeAndNil(Shapes) end;
    finally FreeAndNil(Loaded) end;
  finally FreeAndNil(Original) end;
end;

procedure TTestX3DLoadGltf.TestSaveLoadQuads;
const
  ExpectedIndexes: array [0..11] of Int32 = (0, 1, 2, 0, 2, 3, 4, 5, 6, 4, 6, 7);
var
  Original, Loaded: TX3DRootNode;
  Shape: TShapeNode;
  QuadSet: TQuadSetNode;
  Coord: TCoordinateNode;
  Shapes: TX3DNodeList;
  TriangleSet: TIndexedTriangleSetNode;
  I: Integer;
begin
  Original := TX3DRootNode.Create;
  try
    // QuadSet with 2 quads, the last vertex (not forming a quad) is ignored
    QuadSet := TQuadSetNode.Create;
    Coord := TCoordinateNode.Create;
    Coord.SetPoint([
      Vector3(0, 0, 0), Vector3(1, 0, 0), Vector3(1, 1, 0), Vector3(0, 1, 0),
      Vector3(2, 0, 0), Vector3(3, 0, 0), Vector3(3, 1, 0), Vector3(2, 1, 0),
      Vector3(5, 5, 5)
    ]);
    QuadSet.Coord := Coord;
    Shape := TShapeNode.Create;
    Shape.Geometry := QuadSet;
    Original.AddChildren(Shape);

    // Rectangle2D is saved through its proxy, which is a QuadSet
    Shape := TShapeNode.Create;
    Shape.Geometry := TRectangle2DNode.Create;
    Original.AddChildren(Shape);

    Loaded := SaveLoadGltf(Original);
    try
      Shapes := TX3DNodeList.Create(false);
      try
        FindShapeNodes(Loaded, Shapes);
        AssertEquals(2, Shapes.Count);

        TriangleSet := (Shapes[0] as TShapeNode).Geometry as TIndexedTriangleSetNode;
        AssertEquals(9, (TriangleSet.Coord as TCoordinateNode).FdPoint.Count);
        AssertEquals(Length(ExpectedIndexes), TriangleSet.FdIndex.Count);
        for I := 0 to High(ExpectedIndexes) do
          AssertEquals(ExpectedIndexes[I], TriangleSet.FdIndex.Items[I]);

        TriangleSet := (Shapes[1] as TShapeNode).Geometry as TIndexedTriangleSetNode;
        AssertEquals(4, (TriangleSet.Coord as TCoordinateNode).FdPoint.Count);
        AssertEquals(6, TriangleSet.FdIndex.Count);
        AssertTrue(TriangleSet.TexCoord <> nil);
      finally FreeAndNil(Shapes) end;
    finally FreeAndNil(Loaded) end;
  finally FreeAndNil(Original) end;
end;

procedure TTestX3DLoadGltf.TestSaveShapeWithoutMesh;
var
  Original, Loaded: TX3DRootNode;
  Shape: TShapeNode;
  TriangleSet: TTriangleSetNode;
  Text: TTextNode;
  IndexedLineSet: TIndexedLineSetNode;
  Coord: TCoordinateNode;
  Shapes: TX3DNodeList;
begin
  Original := TX3DRootNode.Create;
  try
    Shape := TShapeNode.Create;
    TriangleSet := TTriangleSetNode.Create;
    Coord := TCoordinateNode.Create;
    Coord.SetPoint([Vector3(0, 0, 0), Vector3(1, 0, 0), Vector3(0, 1, 0)]);
    TriangleSet.Coord := Coord;
    Shape.Geometry := TriangleSet;
    Original.AddChildren(Shape);

    { Shapes below have nothing saved,
      they must not reuse the mesh of the previous shape. }

    // Text is not saved
    Shape := TShapeNode.Create;
    Text := TTextNode.Create;
    Text.SetString(['AB']);
    Shape.Geometry := Text;
    Original.AddChildren(Shape);

    // Lines with invalid vertex index are not saved
    Shape := TShapeNode.Create;
    IndexedLineSet := TIndexedLineSetNode.Create;
    Coord := TCoordinateNode.Create;
    Coord.SetPoint([Vector3(0, 0, 0), Vector3(1, 0, 0)]);
    IndexedLineSet.Coord := Coord;
    IndexedLineSet.SetCoordIndex([0, 1, 2]);
    Shape.Geometry := IndexedLineSet;
    Original.AddChildren(Shape);

    Loaded := SaveLoadGltf(Original);
    try
      Shapes := TX3DNodeList.Create(false);
      try
        FindShapeNodes(Loaded, Shapes);
        AssertEquals(1, Shapes.Count);
      finally FreeAndNil(Shapes) end;
    finally FreeAndNil(Loaded) end;
  finally FreeAndNil(Original) end;
end;

procedure TTestX3DLoadGltf.TestRoundTripGltfFile;
var
  Original, Loaded: TX3DRootNode;
  Stream: TMemoryStream;
  TestFile: String;
begin
  // Test loading a glTF file, saving it, and loading again
  TestFile := 'castle-data:/gltf/quaternius/Bunny.gltf';

  // Skip if test file doesn't exist
  if not UriFileExists(TestFile) then
    Exit;

  Original := LoadNode(TestFile);
  try
    // Save to memory stream
    Stream := TMemoryStream.Create;
    try
      SaveNode(Original, Stream, 'model/gltf+json');
      Stream.Position := 0;

      // Load back
      Loaded := LoadNode(Stream, '', 'model/gltf+json');
      try
        // Basic verification - both should have children
        AssertTrue('Original should have children', Original.FdChildren.Count > 0);
        AssertTrue('Loaded should have children', Loaded.FdChildren.Count > 0);
      finally
        FreeAndNil(Loaded);
      end;
    finally
      FreeAndNil(Stream);
    end;
  finally
    FreeAndNil(Original);
  end;
end;

type
  { Count TSkinNode instances (and shapes gathered in them) and all TShapeNode
    instances, to be used as callbacks for TX3DNode.EnumerateNodes. }
  TSkinNodesCounter = class
    SkinCount, ShapesInSkins, TotalShapes: Integer;
    procedure HandleSkinNode(Node: TX3DNode);
    procedure HandleShapeNode(Node: TX3DNode);
  end;

procedure TSkinNodesCounter.HandleSkinNode(Node: TX3DNode);
begin
  Inc(SkinCount);
  Inc(ShapesInSkins, (Node as TSkinNode).FdShapes.Count);
end;

procedure TSkinNodesCounter.HandleShapeNode(Node: TX3DNode);
begin
  Inc(TotalShapes);
end;

procedure TTestX3DLoadGltf.TestDuplicateIdenticalSkins;
var
  Loaded: TX3DRootNode;
  Counter: TSkinNodesCounter;
begin
  { Some glTF exporters (e.g. UnityGLTF) declare multiple, but identical, skins:
    different glTF skin indexes that have the same skeleton, joints and
    inverse bind matrices. We merge them into a single X3D TSkinNode that
    gathers shapes of all the meshes referencing these skins.

    Testcase from https://forum.castle-engine.io/t/cge-doesnt-load-process-some-glb-models/2158
    reduced to a minimal model: 2 meshes ("body-mesh", "head-mesh"), each
    referencing a distinct but identical skin. }

  Loaded := LoadNode('castle-data:/gltf/duplicate_identical_skins.gltf');
  try
    Counter := TSkinNodesCounter.Create;
    try
      Loaded.EnumerateNodes(TSkinNode,
        {$ifdef FPC}@{$endif} Counter.HandleSkinNode, false);

      // 2 identical glTF skins resulted in only 1 TSkinNode
      AssertEquals('Identical skins should be merged into a single TSkinNode',
        1, Counter.SkinCount);

      // Both meshes (body and head) gathered in the one skin node
      AssertEquals('Both skinned meshes should be present in the merged skin',
        2, Counter.ShapesInSkins);
    finally FreeAndNil(Counter) end;
  finally FreeAndNil(Loaded) end;
end;

procedure TTestX3DLoadGltf.TestNonIdenticalSkins;
var
  Loaded: TX3DRootNode;
  Counter: TSkinNodesCounter;
begin
  { Two skins that share the same skeleton and joints, but have *different*
    inverse bind matrices, so they are *not* equivalent and cannot be merged.
    This is not supported (a single skeleton subtree cannot be reparented into
    two TSkinNode instances), so we keep only one skin and leave the other
    mesh in place (unanimated) -- but we must not lose it.

    Minimal model: 2 meshes ("body-mesh", "head-mesh"), each referencing a
    distinct skin with the same joints but different inverse bind matrices.

    Note: which of the two skins "wins" is not deterministic (it depends on the
    skins iteration order), so we only assert order-independent facts: exactly
    one skin node, with one shape, and both meshes still present in the scene. }

  Loaded := LoadNode('castle-data:/gltf/non_identical_skins.gltf');
  try
    Counter := TSkinNodesCounter.Create;
    try
      Loaded.EnumerateNodes(TSkinNode,
        {$ifdef FPC}@{$endif} Counter.HandleSkinNode, false);
      Loaded.EnumerateNodes(TShapeNode,
        {$ifdef FPC}@{$endif} Counter.HandleShapeNode, false);

      // Non-equivalent skins are not merged; only one skin survives
      AssertEquals('Non-identical skins sharing a skeleton should result in 1 TSkinNode',
        1, Counter.SkinCount);

      // Only the surviving skin's mesh is gathered as a skinned shape
      AssertEquals('Only one mesh should be skinned (the other skin is discarded)',
        1, Counter.ShapesInSkins);

      // Both meshes must still be present in the scene (the discarded skin's
      // mesh stays in place, unanimated, and must not be lost)
      AssertEquals('Both meshes must remain present in the scene',
        2, Counter.TotalShapes);
    finally FreeAndNil(Counter) end;
  finally FreeAndNil(Loaded) end;
end;

initialization
  RegisterTest(TTestX3DLoadGltf);
end.
