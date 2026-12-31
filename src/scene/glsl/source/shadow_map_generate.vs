/* Vertex shader when generating shadow maps.

   When CASTLE_SKIN_ANIMATION_WITH_SHADOW_MAPS is defined, this must be preceded by the code of
   skin_animation.vs, which defines PLUG_vertex_object_space_change. */

uniform mat4 castle_ModelViewMatrix;
uniform mat4 castle_ProjectionMatrix;
attribute vec4 castle_Vertex;

#ifdef ALPHA_TEST
attribute vec4 castle_MultiTexCoord0;
varying vec2 castle_TexCoord0_XY;
#endif

void main(void)
{
  vec4 vertex_object = castle_Vertex;

  #ifdef CASTLE_SKIN_ANIMATION_WITH_SHADOW_MAPS
  vec3 normal_object = vec3(0.0, 0.0, 1.0); // not used for shadow maps
  PLUG_vertex_object_space_change(vertex_object, normal_object);
  #endif

  gl_Position = castle_ProjectionMatrix * (castle_ModelViewMatrix * vertex_object);

  #ifdef ALPHA_TEST
  castle_TexCoord0_XY = castle_MultiTexCoord0.xy;
  #endif
}
