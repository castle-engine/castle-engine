{ -*- buffer-read-only: t -*- }
{ DON'T EDIT -- this file was automatically generated from "source/shadow_map_generate.vs" }
'/* Vertex shader when generating shadow maps.' + LineEnding +
'' + LineEnding +
'   When CASTLE_SKIN_ANIMATION_WITH_SHADOW_MAPS is defined, this must be preceded by the code of' + LineEnding +
'   skin_animation.vs, which defines PLUG_vertex_object_space_change. */' + LineEnding +
'' + LineEnding +
'uniform mat4 castle_ModelViewMatrix;' + LineEnding +
'uniform mat4 castle_ProjectionMatrix;' + LineEnding +
'attribute vec4 castle_Vertex;' + LineEnding +
'' + LineEnding +
'#ifdef ALPHA_TEST' + LineEnding +
'attribute vec4 castle_MultiTexCoord0;' + LineEnding +
'varying vec2 castle_TexCoord0_XY;' + LineEnding +
'#endif' + LineEnding +
'' + LineEnding +
'void main(void)' + LineEnding +
'{' + LineEnding +
'  vec4 vertex_object = castle_Vertex;' + LineEnding +
'' + LineEnding +
'  #ifdef CASTLE_SKIN_ANIMATION_WITH_SHADOW_MAPS' + LineEnding +
'  vec3 normal_object = vec3(0.0, 0.0, 1.0); // not used for shadow maps' + LineEnding +
'  PLUG_vertex_object_space_change(vertex_object, normal_object);' + LineEnding +
'  #endif' + LineEnding +
'' + LineEnding +
'  gl_Position = castle_ProjectionMatrix * (castle_ModelViewMatrix * vertex_object);' + LineEnding +
'' + LineEnding +
'  #ifdef ALPHA_TEST' + LineEnding +
'  castle_TexCoord0_XY = castle_MultiTexCoord0.xy;' + LineEnding +
'  #endif' + LineEnding +
'}' + LineEnding +
''
