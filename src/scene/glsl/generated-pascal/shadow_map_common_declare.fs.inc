{ -*- buffer-read-only: t -*- }
{ DON'T EDIT -- this file was automatically generated from "source/shadow_map_common_declare.fs" }
'/* Forward declarations for public functions in shadow_map_common.fs */' + LineEnding +
'' + LineEnding +
'float shadow_Simple(' + LineEnding +
'  sampler2DShadow shadowMap,' + LineEnding +
'  const shadowsPrecision vec4 shadowMapCoord,' + LineEnding +
'  const in float size);' + LineEnding +
'float shadow_PCF4Bilinear(' + LineEnding +
'  sampler2DShadow shadowMap,' + LineEnding +
'  const shadowsPrecision vec4 shadowMapCoord,' + LineEnding +
'  const in float size);' + LineEnding +
'float shadow_PCF4(' + LineEnding +
'  sampler2DShadow shadowMap,' + LineEnding +
'  const shadowsPrecision vec4 shadowMapCoord,' + LineEnding +
'  const in float size);' + LineEnding +
'float shadow_PCF16(' + LineEnding +
'  sampler2DShadow shadowMap,' + LineEnding +
'  const shadowsPrecision vec4 shadowMapCoord,' + LineEnding +
'  const in float size);' + LineEnding +
'float shadow_VarianceShadowMaps(' + LineEnding +
'  sampler2D shadowMap,' + LineEnding +
'  const shadowsPrecision vec4 shadowMapCoord,' + LineEnding +
'  const in float size);' + LineEnding +
''
