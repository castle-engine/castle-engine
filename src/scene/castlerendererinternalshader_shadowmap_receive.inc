{%MainUnit castlerendererinternalshader.pas}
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

{ Generating shader code for shadow maps. }

{$ifdef read_interface}

//type
  { Generating shadow map shader code.

    Initially, TShader.EnableShadowMap only initialized this and calls PrepareHash.

    Later, once we know we need to generate new code,
    and once light shader code is fully known
    (e.g. we know lighting model, physical or Phong) -> then GenerateCode is called.

    Uniforms are set by SetUniforms (once, after linking)
    and SetDynamicUniforms (each frame). }
  TShadowMapReceiveShader = record
  strict private
    function ShadowMapName: String;
    function ProjectorMatrixName: String;
  public
    TextureUnit: Integer;
    ShadowMap: TGeneratedShadowMapNode;
    procedure PrepareHash(var Hash: TShaderCodeHash);
    procedure GenerateCode(const Shader: TShader);
    procedure SetUniformsOnce(const AProgram: TX3DShaderProgram);
    procedure SetDynamicUniforms(const AProgram: TX3DShaderProgram;
      const RenderingCamera: TRenderingCamera);
  end;

  { List of TShadowMapReceiveShader, containing all shadow maps used
    when rendering one shape.
    The methods here just call corresponding TShadowMapReceiveShader methods
    on all children.
    Follows castlerendererinternalshader_feature_api.md API conventions. }
  TShadowMapReceiveShaderList = class({$ifdef FPC}specialize{$endif} TStructList<TShadowMapReceiveShader>)
  public
    procedure GenerateCode(const Shader: TShader);
    procedure SetUniformsOnce(const AProgram: TX3DShaderProgram);
    procedure SetDynamicUniforms(const AProgram: TX3DShaderProgram;
      const RenderingCamera: TRenderingCamera);
  end;

{$endif read_interface}

{$ifdef read_implementation}

const
  DeclareShadowMapsFunctions = {$I shadow_map_common_declare.fs.inc};

function EffectiveShadowSampling(const ShadowMap: TGeneratedShadowMapNode): TShadowSampling;
const
  { TRendererCache.TextureFloat_IncReference is not implemented on OpenGLES. }
  VarianceShadowMapsImplemented = {$ifdef OpenGLES} false {$else} true {$endif};
begin
  Result := ShadowMap.Sampling;
  if (Result = ssVarianceShadowMaps) and
     not (VarianceShadowMapsImplemented and GLFeatures.TextureFloat) then
    Result := DefaultShadowSampling;
end;

{ TShadowMapReceiveShader ----------------------------------------------------------- }

procedure TShadowMapReceiveShader.PrepareHash(var Hash: TShaderCodeHash);
begin
  Hash.AddInteger(6353 * TextureUnit);
  Hash.AddPointer(ShadowMap);
  // GenerateCode output depends on these ShadowMap properties
  Hash.AddInteger(1009 * (Ord(EffectiveShadowSampling(ShadowMap)) + 1));
  Hash.AddInteger(6359 * ShadowMap.Size);
end;

function TShadowMapReceiveShader.ShadowMapName: String;
begin
  Result := 'castle_shadow_map_' + IntToStr(TextureUnit);
end;

function TShadowMapReceiveShader.ProjectorMatrixName: String;
begin
  Result := 'castle_projector_matrix_' + IntToStr(TextureUnit);
end;

procedure TShadowMapReceiveShader.GenerateCode(const Shader: TShader);
const
  ShadowFunctionSuffix: array[TShadowSampling] of String = (
    'Simple',
    'PCF4',
    'PCF4Bilinear',
    'PCF16',
    'VarianceShadowMaps'
  );
var
  Sampling: TShadowSampling;
  ProjectedTexCoordName: String;
  SamplerType: String;
  ShadowLightShader: TLightShader;
begin
  // we pass here only TGeneratedShadowMapNode with light node set
  Assert(ShadowMap.Light <> nil);

  if not Shader.LightShaders.Find(ShadowMap.Light, ShadowLightShader) then
    Exit;

  Sampling := EffectiveShadowSampling(ShadowMap);

  { For variance shadow maps, use normal sampler2D, not sampler2DShadow }
  if Sampling = ssVarianceShadowMaps then
    SamplerType := 'sampler2D'
  else
    SamplerType := 'sampler2DShadow';

  ProjectedTexCoordName := 'castle_projected_tex_coord_' + IntToStr(TextureUnit);

  { Vertex shader calculates varying vec4:
    current vertex projected into the light node coordinate system.  }
  Shader.Plug(stVertex,
    Format('uniform mat4 %s;', [ProjectorMatrixName]) + NL +
    Format('varying vec4 %s;', [ProjectedTexCoordName]) + NL +
    'void PLUG_vertex_eye_space(const in vec4 vertex_eye, const in vec3 normal_eye)' + NL +
    '{' + NL +
    Format('  %s = %s * vertex_eye;', [ProjectedTexCoordName, ProjectorMatrixName]) + NL +
    '}' + NL);

  { Fragment shader uses this varying vec4 to calculate shadow,
    when given light is applied. }
  Shader.Plug(stFragment,
    Format('uniform %s %s;', [SamplerType, ShadowMapName]) + NL +
    Format('varying shadowsPrecision vec4 %s;', [ProjectedTexCoordName]) + NL +

    // Do not redeclare shadow_Xxx functions on OpenGLES
    {$ifndef OpenGLES}
    DeclareShadowMapsFunctions + NL +
    {$endif}

    'void PLUG_light_scale(inout float scale, const in vec3 normal_eye, const in vec3 light_dir)' + NL +
    '{' +NL+
    Format(
      '  scale *= shadow_%s(%s, %s, %d.0);', [
        ShadowFunctionSuffix[Sampling],
        ShadowMapName,
        ProjectedTexCoordName,
        ShadowMap.Size
      ]
    ) + NL +
    '}',
    ShadowLightShader.Code);
end;

procedure TShadowMapReceiveShader.SetUniformsOnce(const AProgram: TX3DShaderProgram);
begin
  AProgram.SetUniform(ShadowMapName, TextureUnit);
end;

procedure TShadowMapReceiveShader.SetDynamicUniforms(const AProgram: TX3DShaderProgram;
  const RenderingCamera: TRenderingCamera);
const
  ProjectorScalingMatrix: TMatrix4 = (Data:
  ( (0.5,   0,   0, 0),
    (  0, 0.5,   0, 0),
    (  0,   0, 0.5, 0),
    (0.5, 0.5, 0.5, 1) ));
var
  ProjectorMatrix: TMatrix4;
begin
  RenderingCamera.InverseMatrixNeeded;
  ProjectorMatrix := (ProjectorScalingMatrix *
    ShadowMap.Light.GetProjectorMatrix) *
    RenderingCamera.InverseMatrix;
  AProgram.SetUniform(ProjectorMatrixName, ProjectorMatrix);
end;

{ TShadowMapReceiveShaderList ----------------------------------------------------------- }

procedure TShadowMapReceiveShaderList.GenerateCode(const Shader: TShader);
var
  I: Integer;
begin
  for I := 0 to Count - 1 do
    L[I].GenerateCode(Shader);
end;

procedure TShadowMapReceiveShaderList.SetUniformsOnce(const AProgram: TX3DShaderProgram);
var
  I: Integer;
begin
  for I := 0 to Count - 1 do
    L[I].SetUniformsOnce(AProgram);
end;

procedure TShadowMapReceiveShaderList.SetDynamicUniforms(const AProgram: TX3DShaderProgram;
  const RenderingCamera: TRenderingCamera);
var
  I: Integer;
begin
  for I := 0 to Count - 1 do
    L[I].SetDynamicUniforms(AProgram, RenderingCamera);
end;

{$endif read_implementation}
