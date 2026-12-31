{%MainUnit castleinternalrenderer.pas}
{
  Copyright 2023-2026 Michalis Kamburelis.

  This file is part of "Castle Game Engine".

  "Castle Game Engine" is free software; see the file COPYING.md,
  included in this distribution, for details about the copyright.

  "Castle Game Engine" is distributed in the hope that it will be useful,
  but WITHOUT ANY WARRANTY; without even the implied warranty of
  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

  ----------------------------------------------------------------------------
}

{$ifdef read_interface}
//type
  { Minimal shaders to render shapes to shadow maps (shadow_map_generate.vs/fs).
    For shaders that receive shadows, see TShader.EnableShadowMap.
    They support skinned animation on GPU, testcase that it is necessary:
    https://forum.castle-engine.io/t/shadow-map-not-updating-from-an-animated-tcastlescene/2062/4 . }
  TShadowMapCastShaders = class
  strict private
    { Created on demand by ProgramFor. }
    FPrograms: array [
      { variance shadow maps } Boolean,
      { alpha test } Boolean,
      { skin } Boolean,
      { skin joints in texture } Boolean] of TX3DShaderProgramBase;
  public
    destructor Destroy; override;

    { Program to render with given Shader alpha test and skinned animation,
      with uniforms for skinned animation already set. }
    function ProgramFor(const VarianceShadowMaps: Boolean;
      const Shader: TShader): TX3DShaderProgramBase;
  end;

{$endif read_interface}

{$ifdef read_implementation}

destructor TShadowMapCastShaders.Destroy;
var
  VarianceShadowMaps, AlphaTest, Skin, JointsInTexture: Boolean;
begin
  for VarianceShadowMaps := false to true do
    for AlphaTest := false to true do
      for Skin := false to true do
        for JointsInTexture := false to true do
          FreeAndNil(FPrograms[VarianceShadowMaps, AlphaTest, Skin, JointsInTexture]);
  inherited;
end;

function TShadowMapCastShaders.ProgramFor(const VarianceShadowMaps: Boolean;
  const Shader: TShader): TX3DShaderProgramBase;

  procedure Initialize(const VertexCode, FragmentCode: String);
  begin
    Result := TX3DShaderProgramBase.Create;
    Result.AttachVertexShader(VertexCode);
    Result.AttachFragmentShader(FragmentCode);
    Result.Link;
  end;

var
  Skin: TSkinShader;
  JointsInTexture: Boolean;
  Defines, SkinCode: String;
begin
  Skin := Shader.SkinShader;
  JointsInTexture := Skin.Enabled and (Skin.JointTextureUnit >= 0);

  Result := FPrograms[VarianceShadowMaps, Shader.AlphaTest, Skin.Enabled, JointsInTexture];
  if Result = nil then
  begin
    Defines := '';
    SkinCode := '';
    if VarianceShadowMaps then
      Defines := Defines + '#define VARIANCE_SHADOW_MAPS' + NL;
    if Shader.AlphaTest then
      Defines := Defines + '#define ALPHA_TEST' + NL;
    if Skin.Enabled then
      SkinCode := '#define CASTLE_SKIN_ANIMATION_WITH_SHADOW_MAPS' + NL + Skin.VertexCode + NL;

    try
      Initialize(
        Defines + SkinCode + {$I shadow_map_generate.vs.inc},
        Defines + {$I shadow_map_generate.fs.inc});
    except
      on E: EGLSLError do
      begin
        FreeAndNil(Result);
        WritelnWarning('Scene', 'Error compiling/linking GLSL shaders for shadow maps: %s',
          [E.Message]);
        Initialize({$I fallback.vs.inc}, {$I fallback.fs.inc});
      end;
    end;
    FPrograms[VarianceShadowMaps, Shader.AlphaTest, Skin.Enabled, JointsInTexture] := Result;
  end;

  { Set also the "once" uniforms each time, because the program is shared
    by shapes that may have joint texture on different texture units. }
  Skin.SetUniformsOnce(Result);
  Skin.SetDynamicUniforms(Result);
end;

{$endif read_implementation}
