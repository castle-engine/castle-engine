{ -*- buffer-read-only: t -*- }
{ DON'T EDIT -- this file was automatically generated from "source/shadow_map_common.fs" }
'/* Shadow map functions.' + LineEnding +
'   Declaration of the (public) functions of it are in shadow_map_common_declare.fs . */' + LineEnding +
'' + LineEnding +
'float castleShadow2D(sampler2DShadow shadowMap, const shadowsPrecision vec3 shadowMapCoord)' + LineEnding +
'{' + LineEnding +
'  /* On OpenGLES, we require GLSL "300 es" that allows (and requires) to query' + LineEnding +
'     sampler2DShadow using texture*, not shadow2D* functions.' + LineEnding +
'     See https://stackoverflow.com/a/22426507' + LineEnding +
'     https://www.khronos.org/opengl/wiki/Sampler_(GLSL)' + LineEnding +
'' + LineEnding +
'     Modern GLSL (from #version 140) also requires it.' + LineEnding +
'  */' + LineEnding +
'  #ifdef CASTLE_GLSL_VERSION_UPGRADE' + LineEnding +
'  return texture(shadowMap, shadowMapCoord);' + LineEnding +
'  #else' + LineEnding +
'  return shadow2D(shadowMap, shadowMapCoord).r;' + LineEnding +
'  #endif' + LineEnding +
'}' + LineEnding +
'' + LineEnding +
'float castleShadow2DProj(sampler2DShadow shadowMap, const shadowsPrecision vec4 shadowMapCoord)' + LineEnding +
'{' + LineEnding +
'  #ifdef CASTLE_GLSL_VERSION_UPGRADE' + LineEnding +
'  return textureProj(shadowMap, shadowMapCoord);' + LineEnding +
'  #else' + LineEnding +
'  return shadow2DProj(shadowMap, shadowMapCoord).r;' + LineEnding +
'  #endif' + LineEnding +
'}' + LineEnding +
'' + LineEnding +
'/* Common early code for the rest of shadow_xxx functions.' + LineEnding +
'   Returns value < 0 if the result is not yet fully calculated. */' + LineEnding +
'float shadow_Common(const shadowsPrecision vec4 shadowMapCoord,' + LineEnding +
'  out vec2 coord2)' + LineEnding +
'{' + LineEnding +
'  /* Always calculate, as shaders may have undefined behavior if some' + LineEnding +
'     variable is left undefined. */' + LineEnding +
'  coord2 = shadowMapCoord.st / shadowMapCoord.q;' + LineEnding +
'' + LineEnding +
'  /* Avoid back-projecting shadows.' + LineEnding +
'     Assume it is *not* in shadow (avoids having darkness on the other' + LineEnding +
'     side of DirectionaLight). */' + LineEnding +
'  if (shadowMapCoord.z < 0.0) {' + LineEnding +
'    return 1.0;' + LineEnding +
'  } else' + LineEnding +
'' + LineEnding +
'  /* When coord2 is outside (0, 0) - (1, 1) square, it''s never in the shadow.' + LineEnding +
'     This makes sense, see' + LineEnding +
'     https://github.com/castle-engine/castle-engine/issues/308' + LineEnding +
'     and demo-models/shadow_maps/explicit_projection_parameters/' + LineEnding +
'  */' + LineEnding +
'  if (coord2.s < 0.0 || coord2.s > 1.0 ||' + LineEnding +
'      coord2.t < 0.0 || coord2.t > 1.0) {' + LineEnding +
'    return 1.0;' + LineEnding +
'  } else' + LineEnding +
'' + LineEnding +
'  {' + LineEnding +
'    return -1.0; /* Not fully calculated here */' + LineEnding +
'  }' + LineEnding +
'}' + LineEnding +
'' + LineEnding +
'/* How much we are lit, according to the shadow map.' + LineEnding +
'   We define shadow_Xxx for each of Pascal''s TShadowSampling values.' + LineEnding +
'   This, shadow_Simple, is when' + LineEnding +
'   TCastleShadowMap.Sampling = ssSimple or' + LineEnding +
'   TGeneratedShadowMapNode.Sampling = ssSimple. */' + LineEnding +
'float shadow_Simple(' + LineEnding +
'  sampler2DShadow shadowMap,' + LineEnding +
'  const shadowsPrecision vec4 shadowMapCoord,' + LineEnding +
'  const in float size)' + LineEnding +
'{' + LineEnding +
'  vec2 coord2;' + LineEnding +
'  float result = shadow_Common(shadowMapCoord, coord2);' + LineEnding +
'  if (result >= 0.0) return result;' + LineEnding +
'' + LineEnding +
'  return castleShadow2DProj(shadowMap, shadowMapCoord);' + LineEnding +
'}' + LineEnding +
'' + LineEnding +
'float shadow_PCF4Bilinear(' + LineEnding +
'  sampler2DShadow shadowMap,' + LineEnding +
'  const shadowsPrecision vec4 shadowMapCoord,' + LineEnding +
'  const in float size)' + LineEnding +
'{' + LineEnding +
'  vec2 coord2;' + LineEnding +
'  float result = shadow_Common(shadowMapCoord, coord2);' + LineEnding +
'  if (result >= 0.0) return result;' + LineEnding +
'' + LineEnding +
'  /* We have to scale up/down by texture size to make the floor/fract' + LineEnding +
'     perform real bilinear filtering.' + LineEnding +
'     This also means that we have to handle xy and z separately. */' + LineEnding +
'  vec2 tc_full = size * coord2;' + LineEnding +
'  float z = shadowMapCoord.z / shadowMapCoord.w;' + LineEnding +
'' + LineEnding +
'  vec2 tc = floor(tc_full.xy);' + LineEnding +
'  vec2 f = fract(tc_full.xy);' + LineEnding +
'  vec2 f1 = vec2(1.0, 1.0) - f;' + LineEnding +
'' + LineEnding +
'  return' + LineEnding +
'    castleShadow2D(shadowMap, vec3( tc.x        / size,  tc.y        / size, z)) * f1.x * f1.y +' + LineEnding +
'    castleShadow2D(shadowMap, vec3( tc.x        / size, (tc.y + 1.0) / size, z)) * f1.x *  f.y +' + LineEnding +
'    castleShadow2D(shadowMap, vec3((tc.x + 1.0) / size,  tc.y        / size, z)) *  f.x * f1.y +' + LineEnding +
'    castleShadow2D(shadowMap, vec3((tc.x + 1.0) / size, (tc.y + 1.0) / size, z)) *  f.x *  f.y;' + LineEnding +
'}' + LineEnding +
'' + LineEnding +
'float shadow_PCF4(' + LineEnding +
'  sampler2DShadow shadowMap,' + LineEnding +
'  const shadowsPrecision vec4 shadowMapCoord,' + LineEnding +
'  const in float size)' + LineEnding +
'{' + LineEnding +
'  vec2 coord2;' + LineEnding +
'  float result = shadow_Common(shadowMapCoord, coord2);' + LineEnding +
'  if (result >= 0.0) return result;' + LineEnding +
'' + LineEnding +
'  /* PCF with 2x2 kernel */' + LineEnding +
'  float offset = shadowMapCoord.w / size;' + LineEnding +
'  return (' + LineEnding +
'    castleShadow2DProj(shadowMap, shadowMapCoord + vec4(-offset, -offset, 0.0, 0.0)) +' + LineEnding +
'    castleShadow2DProj(shadowMap, shadowMapCoord + vec4(-offset,  offset, 0.0, 0.0)) +' + LineEnding +
'    castleShadow2DProj(shadowMap, shadowMapCoord + vec4( offset,  offset, 0.0, 0.0)) +' + LineEnding +
'    castleShadow2DProj(shadowMap, shadowMapCoord + vec4( offset, -offset, 0.0, 0.0))' + LineEnding +
'    ) / 4.0;' + LineEnding +
'}' + LineEnding +
'' + LineEnding +
'float shadow_PCF16(' + LineEnding +
'  sampler2DShadow shadowMap,' + LineEnding +
'  const shadowsPrecision vec4 shadowMapCoord,' + LineEnding +
'  const in float size)' + LineEnding +
'{' + LineEnding +
'  vec2 coord2;' + LineEnding +
'  float result = shadow_Common(shadowMapCoord, coord2);' + LineEnding +
'  if (result >= 0.0) return result;' + LineEnding +
'' + LineEnding +
'  float offset = shadowMapCoord.w / size;' + LineEnding +
'  return' + LineEnding +
'    (' + LineEnding +
'      castleShadow2DProj(shadowMap, shadowMapCoord + vec4(-offset * 1.5, -offset * 1.5, 0.0, 0.0)) +' + LineEnding +
'      castleShadow2DProj(shadowMap, shadowMapCoord + vec4(-offset * 1.5, -offset * 0.5, 0.0, 0.0)) +' + LineEnding +
'      castleShadow2DProj(shadowMap, shadowMapCoord + vec4(-offset * 0.5, -offset * 0.5, 0.0, 0.0)) +' + LineEnding +
'      castleShadow2DProj(shadowMap, shadowMapCoord + vec4(-offset * 0.5, -offset * 1.5, 0.0, 0.0)) +' + LineEnding +
'' + LineEnding +
'      castleShadow2DProj(shadowMap, shadowMapCoord + vec4(-offset * 1.5,  offset * 1.5, 0.0, 0.0)) +' + LineEnding +
'      castleShadow2DProj(shadowMap, shadowMapCoord + vec4(-offset * 1.5,  offset * 0.5, 0.0, 0.0)) +' + LineEnding +
'      castleShadow2DProj(shadowMap, shadowMapCoord + vec4(-offset * 0.5,  offset * 0.5, 0.0, 0.0)) +' + LineEnding +
'      castleShadow2DProj(shadowMap, shadowMapCoord + vec4(-offset * 0.5,  offset * 1.5, 0.0, 0.0)) +' + LineEnding +
'' + LineEnding +
'      castleShadow2DProj(shadowMap, shadowMapCoord + vec4( offset * 1.5,  offset * 1.5, 0.0, 0.0)) +' + LineEnding +
'      castleShadow2DProj(shadowMap, shadowMapCoord + vec4( offset * 1.5,  offset * 0.5, 0.0, 0.0)) +' + LineEnding +
'      castleShadow2DProj(shadowMap, shadowMapCoord + vec4( offset * 0.5,  offset * 0.5, 0.0, 0.0)) +' + LineEnding +
'      castleShadow2DProj(shadowMap, shadowMapCoord + vec4( offset * 0.5,  offset * 1.5, 0.0, 0.0)) +' + LineEnding +
'' + LineEnding +
'      castleShadow2DProj(shadowMap, shadowMapCoord + vec4( offset * 1.5, -offset * 1.5, 0.0, 0.0)) +' + LineEnding +
'      castleShadow2DProj(shadowMap, shadowMapCoord + vec4( offset * 1.5, -offset * 0.5, 0.0, 0.0)) +' + LineEnding +
'      castleShadow2DProj(shadowMap, shadowMapCoord + vec4( offset * 0.5, -offset * 0.5, 0.0, 0.0)) +' + LineEnding +
'      castleShadow2DProj(shadowMap, shadowMapCoord + vec4( offset * 0.5, -offset * 1.5, 0.0, 0.0))' + LineEnding +
'    )' + LineEnding +
'    / 16.0;' + LineEnding +
'}' + LineEnding +
'' + LineEnding +
'/* Extract shadow (how much light reaches the point) from variance shadow map.' + LineEnding +
'   This closely follows VSM presentation, slide 16. */' + LineEnding +
'float shadow_VarianceShadowMaps(sampler2D shadowMap, const shadowsPrecision vec4 shadowMapCoord, const in float size)' + LineEnding +
'{' + LineEnding +
'  vec2 coord2;' + LineEnding +
'  float result = shadow_Common(shadowMapCoord, coord2);' + LineEnding +
'  if (result >= 0.0) return result;' + LineEnding +
'' + LineEnding +
'  vec4 moments = texture2D(shadowMap, coord2);' + LineEnding +
'  float distance_to_light = shadowMapCoord.z / shadowMapCoord.q;' + LineEnding +
'' + LineEnding +
'  if (distance_to_light <= moments[0])' + LineEnding +
'    return 1.0; else' + LineEnding +
'  {' + LineEnding +
'    float E_x2 = moments[1];' + LineEnding +
'    float Ex_2 = moments[0] * moments[0];' + LineEnding +
'    float variance = E_x2 - Ex_2;' + LineEnding +
'    float m_d = moments[0] - distance_to_light;' + LineEnding +
'    return variance / (variance + m_d * m_d);' + LineEnding +
'  }' + LineEnding +
'}' + LineEnding +
''
