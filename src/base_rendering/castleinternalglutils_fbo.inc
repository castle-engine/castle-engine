{%MainUnit castleinternalglutils.pas}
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

{ Part of CastleInternalGLUtils unit: FBO utils. }

{$ifdef read_interface}

{ Currently bound TGLFramebuffer. May be GLObjectNone.

  Call this only after checking @link(TGLFeatures.Framebuffer)
  (we don't check it here, so we work even during @link(TGLFeatures)
  constructor). }
function GetCurrentFbo: TGLFramebuffer;

{$endif read_interface}

{$ifdef read_implementation}

function GetCurrentFbo: TGLFramebuffer;
{$ifdef CASTLE_WEBGL}
var
  ResultVariant: Variant;
{$endif}
begin
  {$ifdef CASTLE_WEBGL}
  { Querying for GL_FRAMEBUFFER_BINDING returns
    WebGLFramebuffer (our TGLFramebuffer) or null according to
    https://developer.mozilla.org/en-US/docs/Web/API/WebGLRenderingContext/getParameter ,
    which is exactly what we want. }
  ResultVariant := GL.getParameter(GL_FRAMEBUFFER_BINDING);
  // WebGL getParameter(GL_FRAMEBUFFER_BINDING) returns "null" if no FBO is bound.
  // See https://wiki.lazarus.freepascal.org/WebAssembly/DOM how to check for null and typecast.
  if VarIsNull(ResultVariant) then
    Result := GLObjectNone
  else
    Result := TJSWebGLFramebuffer.Cast(ResultVariant);
  {$else}
  Result := glGetInteger(GL_FRAMEBUFFER_BINDING);
  {$endif}
end;

{$endif read_implementation}
