/* Forward declarations for public functions in shadow_map_common.fs */

float shadow_Simple(
  sampler2DShadow shadowMap,
  const shadowsPrecision vec4 shadowMapCoord,
  const in float size);
float shadow_PCF4Bilinear(
  sampler2DShadow shadowMap,
  const shadowsPrecision vec4 shadowMapCoord,
  const in float size);
float shadow_PCF4(
  sampler2DShadow shadowMap,
  const shadowsPrecision vec4 shadowMapCoord,
  const in float size);
float shadow_PCF16(
  sampler2DShadow shadowMap,
  const shadowsPrecision vec4 shadowMapCoord,
  const in float size);
float shadow_VarianceShadowMaps(
  sampler2D shadowMap,
  const shadowsPrecision vec4 shadowMapCoord,
  const in float size);
