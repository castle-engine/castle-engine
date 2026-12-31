/* Shadow map functions.
   Declaration of the (public) functions of it are in shadow_map_common_declare.fs . */

float castleShadow2D(sampler2DShadow shadowMap, const shadowsPrecision vec3 shadowMapCoord)
{
  /* On OpenGLES, we require GLSL "300 es" that allows (and requires) to query
     sampler2DShadow using texture*, not shadow2D* functions.
     See https://stackoverflow.com/a/22426507
     https://www.khronos.org/opengl/wiki/Sampler_(GLSL)

     Modern GLSL (from #version 140) also requires it.
  */
  #ifdef CASTLE_GLSL_VERSION_UPGRADE
  return texture(shadowMap, shadowMapCoord);
  #else
  return shadow2D(shadowMap, shadowMapCoord).r;
  #endif
}

float castleShadow2DProj(sampler2DShadow shadowMap, const shadowsPrecision vec4 shadowMapCoord)
{
  #ifdef CASTLE_GLSL_VERSION_UPGRADE
  return textureProj(shadowMap, shadowMapCoord);
  #else
  return shadow2DProj(shadowMap, shadowMapCoord).r;
  #endif
}

/* Common early code for the rest of shadow_xxx functions.
   Returns value < 0 if the result is not yet fully calculated. */
float shadow_Common(const shadowsPrecision vec4 shadowMapCoord,
  out vec2 coord2)
{
  /* Always calculate, as shaders may have undefined behavior if some
     variable is left undefined. */
  coord2 = shadowMapCoord.st / shadowMapCoord.q;

  /* Avoid back-projecting shadows.
     Assume it is *not* in shadow (avoids having darkness on the other
     side of DirectionaLight). */
  if (shadowMapCoord.z < 0.0) {
    return 1.0;
  } else

  /* When coord2 is outside (0, 0) - (1, 1) square, it's never in the shadow.
     This makes sense, see
     https://github.com/castle-engine/castle-engine/issues/308
     and demo-models/shadow_maps/explicit_projection_parameters/
  */
  if (coord2.s < 0.0 || coord2.s > 1.0 ||
      coord2.t < 0.0 || coord2.t > 1.0) {
    return 1.0;
  } else

  {
    return -1.0; /* Not fully calculated here */
  }
}

/* How much we are lit, according to the shadow map.
   We define shadow_Xxx for each of Pascal's TShadowSampling values.
   This, shadow_Simple, is when
   TCastleShadowMap.Sampling = ssSimple or
   TGeneratedShadowMapNode.Sampling = ssSimple. */
float shadow_Simple(
  sampler2DShadow shadowMap,
  const shadowsPrecision vec4 shadowMapCoord,
  const in float size)
{
  vec2 coord2;
  float result = shadow_Common(shadowMapCoord, coord2);
  if (result >= 0.0) return result;

  return castleShadow2DProj(shadowMap, shadowMapCoord);
}

float shadow_PCF4Bilinear(
  sampler2DShadow shadowMap,
  const shadowsPrecision vec4 shadowMapCoord,
  const in float size)
{
  vec2 coord2;
  float result = shadow_Common(shadowMapCoord, coord2);
  if (result >= 0.0) return result;

  /* We have to scale up/down by texture size to make the floor/fract
     perform real bilinear filtering.
     This also means that we have to handle xy and z separately. */
  vec2 tc_full = size * coord2;
  float z = shadowMapCoord.z / shadowMapCoord.w;

  vec2 tc = floor(tc_full.xy);
  vec2 f = fract(tc_full.xy);
  vec2 f1 = vec2(1.0, 1.0) - f;

  return
    castleShadow2D(shadowMap, vec3( tc.x        / size,  tc.y        / size, z)) * f1.x * f1.y +
    castleShadow2D(shadowMap, vec3( tc.x        / size, (tc.y + 1.0) / size, z)) * f1.x *  f.y +
    castleShadow2D(shadowMap, vec3((tc.x + 1.0) / size,  tc.y        / size, z)) *  f.x * f1.y +
    castleShadow2D(shadowMap, vec3((tc.x + 1.0) / size, (tc.y + 1.0) / size, z)) *  f.x *  f.y;
}

float shadow_PCF4(
  sampler2DShadow shadowMap,
  const shadowsPrecision vec4 shadowMapCoord,
  const in float size)
{
  vec2 coord2;
  float result = shadow_Common(shadowMapCoord, coord2);
  if (result >= 0.0) return result;

  /* PCF with 2x2 kernel */
  float offset = shadowMapCoord.w / size;
  return (
    castleShadow2DProj(shadowMap, shadowMapCoord + vec4(-offset, -offset, 0.0, 0.0)) +
    castleShadow2DProj(shadowMap, shadowMapCoord + vec4(-offset,  offset, 0.0, 0.0)) +
    castleShadow2DProj(shadowMap, shadowMapCoord + vec4( offset,  offset, 0.0, 0.0)) +
    castleShadow2DProj(shadowMap, shadowMapCoord + vec4( offset, -offset, 0.0, 0.0))
    ) / 4.0;
}

float shadow_PCF16(
  sampler2DShadow shadowMap,
  const shadowsPrecision vec4 shadowMapCoord,
  const in float size)
{
  vec2 coord2;
  float result = shadow_Common(shadowMapCoord, coord2);
  if (result >= 0.0) return result;

  float offset = shadowMapCoord.w / size;
  return
    (
      castleShadow2DProj(shadowMap, shadowMapCoord + vec4(-offset * 1.5, -offset * 1.5, 0.0, 0.0)) +
      castleShadow2DProj(shadowMap, shadowMapCoord + vec4(-offset * 1.5, -offset * 0.5, 0.0, 0.0)) +
      castleShadow2DProj(shadowMap, shadowMapCoord + vec4(-offset * 0.5, -offset * 0.5, 0.0, 0.0)) +
      castleShadow2DProj(shadowMap, shadowMapCoord + vec4(-offset * 0.5, -offset * 1.5, 0.0, 0.0)) +

      castleShadow2DProj(shadowMap, shadowMapCoord + vec4(-offset * 1.5,  offset * 1.5, 0.0, 0.0)) +
      castleShadow2DProj(shadowMap, shadowMapCoord + vec4(-offset * 1.5,  offset * 0.5, 0.0, 0.0)) +
      castleShadow2DProj(shadowMap, shadowMapCoord + vec4(-offset * 0.5,  offset * 0.5, 0.0, 0.0)) +
      castleShadow2DProj(shadowMap, shadowMapCoord + vec4(-offset * 0.5,  offset * 1.5, 0.0, 0.0)) +

      castleShadow2DProj(shadowMap, shadowMapCoord + vec4( offset * 1.5,  offset * 1.5, 0.0, 0.0)) +
      castleShadow2DProj(shadowMap, shadowMapCoord + vec4( offset * 1.5,  offset * 0.5, 0.0, 0.0)) +
      castleShadow2DProj(shadowMap, shadowMapCoord + vec4( offset * 0.5,  offset * 0.5, 0.0, 0.0)) +
      castleShadow2DProj(shadowMap, shadowMapCoord + vec4( offset * 0.5,  offset * 1.5, 0.0, 0.0)) +

      castleShadow2DProj(shadowMap, shadowMapCoord + vec4( offset * 1.5, -offset * 1.5, 0.0, 0.0)) +
      castleShadow2DProj(shadowMap, shadowMapCoord + vec4( offset * 1.5, -offset * 0.5, 0.0, 0.0)) +
      castleShadow2DProj(shadowMap, shadowMapCoord + vec4( offset * 0.5, -offset * 0.5, 0.0, 0.0)) +
      castleShadow2DProj(shadowMap, shadowMapCoord + vec4( offset * 0.5, -offset * 1.5, 0.0, 0.0))
    )
    / 16.0;
}

/* Extract shadow (how much light reaches the point) from variance shadow map.
   This closely follows VSM presentation, slide 16. */
float shadow_VarianceShadowMaps(sampler2D shadowMap, const shadowsPrecision vec4 shadowMapCoord, const in float size)
{
  vec2 coord2;
  float result = shadow_Common(shadowMapCoord, coord2);
  if (result >= 0.0) return result;

  vec4 moments = texture2D(shadowMap, coord2);
  float distance_to_light = shadowMapCoord.z / shadowMapCoord.q;

  if (distance_to_light <= moments[0])
    return 1.0; else
  {
    float E_x2 = moments[1];
    float Ex_2 = moments[0] * moments[0];
    float variance = E_x2 - Ex_2;
    float m_d = moments[0] - distance_to_light;
    return variance / (variance + m_d * m_d);
  }
}
