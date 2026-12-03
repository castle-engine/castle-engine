{%MainUnit x3dnodes.pas}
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

{ X_ITE material extensions.
  These nodes are not part of the X3D specification, they are X_ITE extensions
  that express glTF KHR_materials_* extensions in X3D.
  See https://create3000.github.io/x_ite/components/overview/ ,
  https://castle-engine.io/roadmap#gltf_material_features . }

{$ifdef read_interface}

  { Abstract node for all X_ITE material extensions,
    that can be placed in @link(TPhysicalMaterialNode.FdExtensions).
    @bold(This X_ITE extension node is not implemented yet.) }
  TAbstractMaterialExtensionNode = class(TAbstractNode)
  {$I auto_generated_node_helpers/x3dnodes_x3dmaterialextensionnode.inc}
  end;

  { Material anisotropy, following glTF KHR_materials_anisotropy extension.
    X_ITE extension node, see
    https://create3000.github.io/x_ite/components/x-ite/anisotropymaterialextension/ .
    @bold(This X_ITE extension node is not implemented yet.) }
  TAnisotropyMaterialExtensionNode = class(TAbstractMaterialExtensionNode)
  {$I auto_generated_node_helpers/x3dnodes_anisotropymaterialextension.inc}
  end;

  { Material clear coat, following glTF KHR_materials_clearcoat extension.
    X_ITE extension node, see
    https://create3000.github.io/x_ite/components/x-ite/clearcoatmaterialextension/ .
    @bold(This X_ITE extension node is not implemented yet.) }
  TClearcoatMaterialExtensionNode = class(TAbstractMaterialExtensionNode)
  {$I auto_generated_node_helpers/x3dnodes_clearcoatmaterialextension.inc}
  end;

  { Material diffuse transmission,
    following glTF KHR_materials_diffuse_transmission extension.
    X_ITE extension node, see
    https://create3000.github.io/x_ite/components/x-ite/diffusetransmissionmaterialextension/ .
    @bold(This X_ITE extension node is not implemented yet.) }
  TDiffuseTransmissionMaterialExtensionNode = class(TAbstractMaterialExtensionNode)
  {$I auto_generated_node_helpers/x3dnodes_diffusetransmissionmaterialextension.inc}
  end;

  { Material dispersion, following glTF KHR_materials_dispersion extension.
    X_ITE extension node, see
    https://create3000.github.io/x_ite/components/x-ite/dispersionmaterialextension/ .
    @bold(This X_ITE extension node is not implemented yet.) }
  TDispersionMaterialExtensionNode = class(TAbstractMaterialExtensionNode)
  {$I auto_generated_node_helpers/x3dnodes_dispersionmaterialextension.inc}
  end;

  { Material emissive strength,
    following glTF KHR_materials_emissive_strength extension.
    X_ITE extension node, see
    https://create3000.github.io/x_ite/components/x-ite/emissivestrengthmaterialextension/ .
    @bold(This X_ITE extension node is not implemented yet.) }
  TEmissiveStrengthMaterialExtensionNode = class(TAbstractMaterialExtensionNode)
  {$I auto_generated_node_helpers/x3dnodes_emissivestrengthmaterialextension.inc}
  end;

  { Material index of refraction, following glTF KHR_materials_ior extension.
    X_ITE extension node, see
    https://create3000.github.io/x_ite/components/x-ite/iormaterialextension/ .
    @bold(This X_ITE extension node is not implemented yet.) }
  TIORMaterialExtensionNode = class(TAbstractMaterialExtensionNode)
  {$I auto_generated_node_helpers/x3dnodes_iormaterialextension.inc}
  end;

  { Material iridescence, following glTF KHR_materials_iridescence extension.
    X_ITE extension node, see
    https://create3000.github.io/x_ite/components/x-ite/iridescencematerialextension/ .
    @bold(This X_ITE extension node is not implemented yet.) }
  TIridescenceMaterialExtensionNode = class(TAbstractMaterialExtensionNode)
  {$I auto_generated_node_helpers/x3dnodes_iridescencematerialextension.inc}
  end;

  { Material retroreflection,
    following glTF KHR_materials_retroreflection extension (draft).
    X_ITE extension node, see
    https://create3000.github.io/x_ite/components/x-ite/retroreflectionmaterialextension/ .
    @bold(This X_ITE extension node is not implemented yet.) }
  TRetroreflectionMaterialExtensionNode = class(TAbstractMaterialExtensionNode)
  {$I auto_generated_node_helpers/x3dnodes_retroreflectionmaterialextension.inc}
  end;

  { Material subsurface scattering, following glTF KHR_materials_scatter extension.
    X_ITE extension node, see
    https://create3000.github.io/x_ite/components/x-ite/scattermaterialextension/ .
    @bold(This X_ITE extension node is not implemented yet.) }
  TScatterMaterialExtensionNode = class(TAbstractMaterialExtensionNode)
  {$I auto_generated_node_helpers/x3dnodes_scattermaterialextension.inc}
  end;

  { Material sheen, following glTF KHR_materials_sheen extension.
    X_ITE extension node, see
    https://create3000.github.io/x_ite/components/x-ite/sheenmaterialextension/ .
    @bold(This X_ITE extension node is not implemented yet.) }
  TSheenMaterialExtensionNode = class(TAbstractMaterialExtensionNode)
  {$I auto_generated_node_helpers/x3dnodes_sheenmaterialextension.inc}
  end;

  { Material specular, following glTF KHR_materials_specular extension.
    X_ITE extension node, see
    https://create3000.github.io/x_ite/components/x-ite/specularmaterialextension/ .
    @bold(This X_ITE extension node is not implemented yet.) }
  TSpecularMaterialExtensionNode = class(TAbstractMaterialExtensionNode)
  {$I auto_generated_node_helpers/x3dnodes_specularmaterialextension.inc}
  end;

  { Material transmission, following glTF KHR_materials_transmission extension.
    X_ITE extension node, see
    https://create3000.github.io/x_ite/components/x-ite/transmissionmaterialextension/ .
    @bold(This X_ITE extension node is not implemented yet.) }
  TTransmissionMaterialExtensionNode = class(TAbstractMaterialExtensionNode)
  {$I auto_generated_node_helpers/x3dnodes_transmissionmaterialextension.inc}
  end;

  { Material volume, following glTF KHR_materials_volume extension.
    X_ITE extension node, see
    https://create3000.github.io/x_ite/components/x-ite/volumematerialextension/ .
    @bold(This X_ITE extension node is not implemented yet.) }
  TVolumeMaterialExtensionNode = class(TAbstractMaterialExtensionNode)
  {$I auto_generated_node_helpers/x3dnodes_volumematerialextension.inc}
  end;

{$endif read_interface}

{$ifdef read_implementation}

{ registration --------------------------------------------------------------- }

procedure RegisterMaterialExtensionsNodes;
begin
  NodesManager.RegisterNodeClasses([
    TAnisotropyMaterialExtensionNode,
    TClearcoatMaterialExtensionNode,
    TDiffuseTransmissionMaterialExtensionNode,
    TDispersionMaterialExtensionNode,
    TEmissiveStrengthMaterialExtensionNode,
    TIORMaterialExtensionNode,
    TIridescenceMaterialExtensionNode,
    TRetroreflectionMaterialExtensionNode,
    TScatterMaterialExtensionNode,
    TSheenMaterialExtensionNode,
    TSpecularMaterialExtensionNode,
    TTransmissionMaterialExtensionNode,
    TVolumeMaterialExtensionNode
  ]);
end;

{$endif read_implementation}
