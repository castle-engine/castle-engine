{%MainUnit castleglutils.pas}
{
  Copyright 2016-2026 Michalis Kamburelis.

  This file is part of "Castle Game Engine".

  "Castle Game Engine" is free software; see the file COPYING.md,
  included in this distribution, for details about the copyright.

  "Castle Game Engine" is distributed in the hope that it will be useful,
  but WITHOUT ANY WARRANTY; without even the implied warranty of
  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

  ----------------------------------------------------------------------------
}

{ Part of CastleGLUtils unit: TGLFeatures and friends. }

{$ifdef read_interface}

type
  { Unused for now.
    Was used to differentiate in TGLFeatures whether something is supported as core or extension,
    but in the end -- this it not needed for anything now.
    Maybe will be useful again in the future.
    @exclude }
  TGLSupport = (gsNone, gsExtension, gsStandard);

const
  { Unused for now.
    Was used to differentiate in TGLFeatures whether something is supported as core or extension,
    but in the end -- this it not needed for anything now.
    Maybe will be useful again in the future.
    @exclude }
  GLSupportNames: array [TGLSupport] of string =
  ( 'None', 'Extension', 'Standard' );

type
  { OpenGL memory information.

    Information comes from either
    @unorderedList(
      @item(@url(https://registry.khronos.org/OpenGL/extensions/NVX/NVX_gpu_memory_info.txt NVX_gpu_memory_info)
        for NVidia GPUs)
      @item(@url(https://registry.khronos.org/OpenGL/extensions/ATI/ATI_meminfo.txt ATI_meminfo)
        for AMD GPUs)
    )
    See the respective extension documentation for more information.

    As the two extensions (NVidia and AMD) expose somewhat different information,
    we do not try to present "uniform" API that hides their differences
    (because it seems we cannot).
    Simply be prepared that some sets of fields below will be always zero. }
  TGLMemoryInfo = class
  strict private
    ExtensionNVidia, ExtensionATI: Boolean;
  public
    { Dedicated video memory, total size (in kb) of the GPU memory.

      Zero if unknown. Available only on (some) NVidia GPUs.  }
    DedicatedVideoMemory: TGLint;

    { Total available memory, total size (in Kb) of the memory
      available for allocations.

      Zero if unknown. Available only on (some) NVidia GPUs.  }
    TotalAvailableMemory: TGLint;

    { Currently available dedicated video memory (in kb),
      currently unused GPU memory.

      Zero if unknown. Available only on (some) NVidia GPUs.  }
    CurrentAvailableVideoMemory: TGLint;

    { Current memory free for a particular feature, in Kb.

      Zero if unknown. Available only on (some) AMD GPUs.  }
    VboFreeMemory, TextureFreeMemory, RenderbufferFreeMemory: TGLint;

    constructor Create;
    procedure Refresh;

    { Detect GPUs with low texture memory.
      Looks at @link(CurrentAvailableVideoMemory) or @link(TextureFreeMemory),
      whichever is available.

      This is useful to detect at runtime when to use e.g. compressed textures
      (S3TC and such) or downscaled textures (using @link(GLTextureScale) or
      @link(TextureLoadingScale)). }
    function LessTextureMemoryThan(const RequiredMemoryKb: Integer): Boolean;
  end;

  { OpenGL(ES) capabilities to request at context creation.
    Use with @link(TGLFeatures.RequestCapabilities). }
  TGLRequestCapabilities = (
    { Use modern GPU code (shaders, VBO etc.) unless it is not possible
      (not supported by GPU).
      This is the default mode.

      GLFeatures.EnableFixedFunction may be @false (preferred) or @true (fallback).

      TODO: At some point, rcAutomatic will automatically require modern context
      with deprecated functionality removed (just like rcForceModern)
      and only fallback on non-modern context if that is not possible.
      For now, rcAutomatic still initializes context with compatibility entry points
      too, although it will not use them if the resulting context is modern.
      We use flag rcForceModern to test whether the "modern (core) context with
      deprecated stuff removed" is worth the hassle, i.e. is there a practical benefit
      (measurable speedup / functionality boost) of not having compatibility entry points. }
    rcAutomatic,

    { Force using deprecated fixed-function even on modern GPUs.
      Should only be used to test our fixed-function code,
      never use this in production code -- you should always strive to use
      modern GPU code.

      GLFeatures.EnableFixedFunction will be always @true.

      We will keep OpenGL API usage at 1.x, for large things (no shaders,
      no VBO) and small things (like querying OpenGL extensions).
      The goal is to really simulate ancient GPU, before shaders were part
      of the OpenGL standard.

      Not possible on OpenGLES, where CGE always uses modern shader pipeline. }
    rcForceFixedFunction,

    { Force initializing modern OpenGL context, with deprecated functionality
      not available.

      Modern context requires support for modern functionality (like shaders)
      and may actually remove support for deprecated functionality (like fixed-function).
      This may provide some additional speedup / functionality at some point
      (but nothing you can really observe in practice, for now, in my experience).

      Using this guarantees you always have GLFeatures.EnableFixedFunction = @false.

      On platforms where we honor this flag at context creation (using glX etc.):
      This even guarantees more: that at least OpenGL version 3.3
      (TGLFeatures.ModernVersionMajor, TGLFeatures.ModernVersionMinor) is available.
      In exchange, it really prohibits using any older deprecated OpenGL API.
      So the code must, when Version_3_3 (or maybe from earlier versions for each
      functionality), use new OpenGL API (and not any deprecated API).

      The specifics what it does:
      We try to initialize "core" profile of OpenGL version 3.3
      (TGLFeatures.ModernVersionMajor, TGLFeatures.ModernVersionMinor). }
    rcForceModern
  );

const
  CapabilitiesStr: array [TGLRequestCapabilities] of String = (
    'automatic',
    'force-fixed-function',
    'force-modern'
  );

type
  { OpenGL(ES) features, analyzed based on extensions and version.
    A single instance of this class is assigned to @link(GLFeatures)
    after the first rendering context was created.
    If you have multiple rendering contexts, our engine assumes they share resources
    and have equal features. }
  TGLFeatures = class
  strict private
    {$if not defined(OpenGLES)}
    FVersion_1_2: Boolean;
    FVersion_1_3: Boolean;
    FVersion_1_4: Boolean;
    FVersion_1_5: Boolean;
    FVersion_2_0: Boolean;
    FVersion_2_1: Boolean;
    FVersion_3_0: Boolean;
    FVersion_3_1: Boolean;
    FVersion_3_2: Boolean;
    FVersion_3_3: Boolean;
    FVersion_4_0: Boolean;
    {$elseif defined(CASTLE_WEBGL)}
    FVersionWebGL_2: Boolean;
    {$else}
    FVersionES_2_0: Boolean;
    FVersionES_3_0: Boolean;
    FVersionES_3_1: Boolean;
    FVersionES_3_2: Boolean;
    {$endif}
    FTextureFilterAnisotropic: Boolean;
    FNV_multisample_filter_hint: Boolean;
    FOcclusionQuery: Boolean;
    FCLAMP_TO_EDGE: TGLenum;
    FMaxTextureSize: Cardinal;
    FMaxLights: Cardinal;
    FMaxCubeMapTextureSize: Cardinal;
    FMaxTexture3DSize: Cardinal;
    FMaxTextureMaxAnisotropy: Single;
    FOcclusionQueryCounterBits: TGLint;
    FMaxRenderbufferSize: TGLuint;
    FMaxClipPlanes: Cardinal;
    FMultisample: Boolean;
    FMaxTextureUnitsFixedFunction: Cardinal;
    FMaxTextureUnitsShaders: Cardinal;
    FUseMultiTexturing: Boolean;
    FTexture3D: Boolean;
    FFramebuffer: Boolean;
    FFramebufferBlit: Boolean;
    FFBOMultiSampling: Boolean;
    FCurrentMultiSampling: Cardinal;
    FPackedDepthStencil: Boolean;
    FShadowVolumesPossible: Boolean;
    FTextureNonPowerOfTwo: Boolean;
    FTextureCubeMap: Boolean;
    FTextureCompression: TTextureCompressions;
    FVertexBufferObject: Boolean;
    FVertexArrayObject: Boolean;
    FBlendConstant: Boolean;
    FTextureFloat: Boolean;
    FTextureFloatLinear: Boolean;
    FTextureDepth, FTextureDepthCompare: Boolean;
    FShaders: Boolean;
    FEnableFixedFunction: Boolean;
    FMemory: TGLMemoryInfo;
    FMaxViewportDimensions: TVector2Integer;
    FTextureModernFormatsAndSwizzle: Boolean;
    {$ifndef CASTLE_WEBGL}
    SupportedExtensions: AnsiString;
    {$endif}
    FRedBits, FGreenBits, FBlueBits, FAlphaBits, FDepthBits, FStencilBits: TGLint;
    FDoubleBuffer: Boolean;
    FLineWidth: TVector2;
    FTextureMaxLevel: Boolean;
    FTransformFeedbackVaryings: Boolean;
    FParallelShaderCompile: Boolean;
    FMaxFragmentUniformComponents: Cardinal;
    FMaxVertexUniformComponents: Cardinal;
    FDepthBufferFormat: TGLenum;
    FDepthTextureInternalFormat: TGLenum;
    FDepthTextureImageType: TGLenum;
    class var
      FRequestCapabilities: TGLRequestCapabilities;
      FDebug: Boolean;
    class procedure SetRequestCapabilities(const Value: TGLRequestCapabilities); static;
    class procedure SetDebug(const Value: Boolean); static;
    procedure InitializeDebug;
  private
    { Is given extension supported.
      In case of WebGL, the extension is also getting enabled by this call.
      (So be sure to first check core, like
      "VersionWebGL_2 and HasExtension(...)"). }
    function HasExtension(const Extension: String): Boolean;
    function AllExtensions: String;
  public
    constructor Create;
    destructor Destroy; override;

    {$if not defined(OpenGLES)}
    const
      { OpenGL version considered "modern" for us,
        that we can use with its "core" profile.

        We need >= 3.2 as before it, there were no profiles (only "forward compatibility").

        We need >= 3.3 as it has texture swizzle.
        When we don't have texture swizzle,
        then we cannot use modern OpenGL texture format constants,
        and so we need compatibility.
        See TextureModernFormatsAndSwizzle . }
      ModernVersionMajor = 3;
      ModernVersionMinor = 3;

    { OpenGL versions supported. }
    property Version_1_2: Boolean read FVersion_1_2;
    property Version_1_3: Boolean read FVersion_1_3;
    property Version_1_4: Boolean read FVersion_1_4;
    property Version_1_5: Boolean read FVersion_1_5;
    property Version_2_0: Boolean read FVersion_2_0;
    property Version_2_1: Boolean read FVersion_2_1;
    property Version_3_0: Boolean read FVersion_3_0;
    property Version_3_1: Boolean read FVersion_3_1;
    property Version_3_2: Boolean read FVersion_3_2;
    property Version_3_3: Boolean read FVersion_3_3;
    property Version_4_0: Boolean read FVersion_4_0;
    {$elseif defined(CASTLE_WEBGL)}
    property VersionWebGL_2: Boolean read FVersionWebGL_2;
    {$else}
    property VersionES_2_0: Boolean read FVersionES_2_0;
    property VersionES_3_0: Boolean read FVersionES_3_0;
    property VersionES_3_1: Boolean read FVersionES_3_1;
    property VersionES_3_2: Boolean read FVersionES_3_2;
    {$endif}

    { Supports anisotropic texture filtering, as EXT_texture_filter_anisotropic extension
      (possible for both OpenGL and OpenGLES).
      This was introduced into OpenGL core late, but is widely available as extension.
      https://www.khronos.org/opengl/wiki/Sampler_Object#Anisotropic_filtering
      https://www.khronos.org/opengl/wiki/Ubiquitous_Extension }
    property TextureFilterAnisotropic: Boolean read FTextureFilterAnisotropic;

    property NV_multisample_filter_hint: Boolean read FNV_multisample_filter_hint;

    { Occlusion query (glGenQueries, glGetQueryObject, glBeginQuery, glEndQuery)
      in core OpenGL or OpenGLES. }
    property OcclusionQuery: Boolean read FOcclusionQuery;

    { GL_CLAMP_TO_EDGE, if available in current OpenGL version.
      Otherwise GL_CLAMP.
      Use this (instead of just GL_CLAMP_TO_EDGE)
      to work with @italic(really ancient) OpenGL versions before 1.2. }
    property CLAMP_TO_EDGE: TGLenum read FCLAMP_TO_EDGE;

    { Constant (for given context) OpenGL limits.
      Initialized to 0 if appropriate OpenGL functionality is not available.

      Note that MaxLights is only relevant if we use OpenGL fixed-function pipeline.
      Otherwise the actual limit is defined purely by
      @link(TCastleRenderOptions.MaxLightsPerShape Scene.RenderOptions.MaxLightsPerShape),
      specific to each TCastleScene,
      and is completely configurable (can be higher or lower than MaxLights).

      @groupBegin }
    property MaxTextureSize: Cardinal read FMaxTextureSize;
    property MaxLights: Cardinal read FMaxLights;
    property MaxCubeMapTextureSize: Cardinal read FMaxCubeMapTextureSize;
    property MaxTexture3DSize: Cardinal read FMaxTexture3DSize;
    property MaxTextureMaxAnisotropy: Single read FMaxTextureMaxAnisotropy;
    property OcclusionQueryCounterBits: TGLint read FOcclusionQueryCounterBits;
    property MaxRenderbufferSize: TGLuint read FMaxRenderbufferSize;
    property MaxClipPlanes: Cardinal read FMaxClipPlanes;
    { @groupEnd }

    { Multisampling is available and can be disabled / enabled by GL_MULTISAMPLE flag
      (it is enabled by default, if buffers have multiple samples available). }
    property Multisample: Boolean read FMultisample;

    { Number of texture units available for fixed-function pipeline.

      Since querying glGetInteger(GL_MAX_TEXTURE_UNITS) is deprecated
      (or not even possible in case of OpenGLES or "core" profile)
      and we want to keep fixed-function support as simple as possible,
      we just assume 2 (the only number guaranteed) if only multi-texturing
      is available (UseMultiTexturing). }
    property MaxTextureUnitsFixedFunction: Cardinal read FMaxTextureUnitsFixedFunction;

    { Number of texture units available for shader pipeline. }
    property MaxTextureUnitsShaders: Cardinal read FMaxTextureUnitsShaders;

    { Are all OpenGL multi-texturing extensions for
      VRML/X3D MultiTexture support available.

      This used to check a couple of multitexturing extensions,
      like ARB_multitexture. Right now, it simply checks for OpenGL 1.3 version.
      It is supported by virtually all existing GPUs.
      So it's acceptable to just check it, and write your code for 1.3,
      and eventual fallback code (when this is false) write only for really
      ancient GPUs. }
    property UseMultiTexturing: Boolean read FUseMultiTexturing;

    { Are 3D textures (GL_TEXTURE_3D, glTexImage3D) supported by core OpenGL or OpenGLES. }
    property Texture3D: Boolean read FTexture3D;

    { Framebuffer supported, by core OpenGL or OpenGLES. }
    property Framebuffer: Boolean read FFramebuffer;

    { glFramebufferBlit supported, by core OpenGL or OpenGLES. }
    property FramebufferBlit: Boolean read FFramebufferBlit;

    { Is multisampling possible for FBO buffers and textures.
      Although these are two orthogonal features of OpenGL,
      in practice you want to use multisample for both FBO buffers and textures,
      or for none --- otherwise, FBO can not be initialized correctly
      when you mix various multisample settings. }
    property FBOMultiSampling: Boolean read FFBOMultiSampling;

    { How multi-sampling was initialized for this OpenGL context.
      Value = 1 means that no multi-sampling is initialized.
      Values > 1 mean that you have multi-sampling, with given number of samples
      per pixel.
      Contrast this with TCastleWindow.MultiSampling or TOpenGLControl.MultiSampling,
      that say @italic(how many samples you wanted to get). }
    property CurrentMultiSampling: Cardinal read FCurrentMultiSampling;

    { Does OpenGL context have depth buffer packed with stencil buffer.
      See OpenGL extensions EXT_packed_depth_stencil and OES_packed_depth_stencil
      (http://www.opengl.org/registry/specs/EXT/packed_depth_stencil.txt,
      https://www.khronos.org/registry/OpenGL/extensions/OES/OES_packed_depth_stencil.txt)
      for explanation what does it mean.

      This is important for FBOs, as the depth/stencil have to be set up differently
      depending on PackedDepthStencil value.
      This is also important for all code using TGLRenderToTexture
      with TGLRenderToTexture.Buffer equal tbDepth or tbColorAndDepth:
      your depth texture must be prepared differently, to include both depth+stencil
      data, to work.

      For now, this is simply equal to GL_EXT_packed_depth_stencil.
      (TODO: for core OpenGL 3, how to detect should we use packed version?
      http://www.opengl.org/registry/specs/ARB/framebuffer_object.txt
      incorporates EXT_packed_depth_stencil, so forward-compatible contexts
      do not need to declare it.
      Should we assume that forward-compatible gl 3 contexts always have
      depth/stencil packed?) }
    property PackedDepthStencil: Boolean read FPackedDepthStencil;

    { Does OpenGL context support shadow volumes.
      This checks do we have:
      - stencil buffer with at least 4 bits
      - stencil operations that wrap (GL_INCR/DECR_WRAP in OpenGL >= 2.0)
      - separate stencil operation (glStencilOpSeparate, without this shadow volumes
        are more complicated, and now we just require it) }
    property ShadowVolumesPossible: Boolean read FShadowVolumesPossible;

    { Are non-power-of-2 textures supported. }
    property TextureNonPowerOfTwo: Boolean read FTextureNonPowerOfTwo;

    { Are cubemaps supported (so you can load to texture targets like
      GL_TEXTURE_CUBE_MAP_POSITIVE/NEGATIVE_X/Y/Z) by core OpenGL or OpenGLES. }
    property TextureCubeMap: Boolean read FTextureCubeMap;

    { Which texture compression formats are supported.
      If this is not [], then we guarantee glCompressedTexImage2D is also supported. }
    property TextureCompression: TTextureCompressions read FTextureCompression;

    { VBO support (in OpenGL (ES) core). }
    property VertexBufferObject: Boolean read FVertexBufferObject;

    { VAO support (in OpenGL (ES) core). }
    property VertexArrayObject: Boolean read FVertexArrayObject;

    { glBlendColor and GL_CONSTANT_ALPHA support. }
    property BlendConstant: Boolean read FBlendConstant;

    { Support for float texture formats. }
    property TextureFloat: Boolean read FTextureFloat;

    { Support for linear filtering of float texture formats.
      Can only be @true when @link(TextureFloat) is @true.

      OpenGL ES and WebGL require separate extension to enable linear filtering,
      and the distinction is important for us, as sometimes float textures
      with nearest filtering are enough: e.g. to pass TSkinNode joints
      information, we use nearest filtering.

      See:

      @unorderedList(
        @item https://registry.khronos.org/OpenGL/extensions/OES/OES_texture_float.txt
        @item https://registry.khronos.org/OpenGL/extensions/OES/OES_texture_float_linear.txt

        @item (only for WebGL1!) https://developer.mozilla.org/en-US/docs/Web/API/OES_texture_float
        @item https://developer.mozilla.org/en-US/docs/Web/API/OES_texture_float_linear
      ) }
    property TextureFloatLinear: Boolean read FTextureFloatLinear;

    { Support for depth texture formats for glTexImage2d. }
    property TextureDepth: Boolean read FTextureDepth;

    { Ability to create depth textures (TextureDepth), to define comparison on them:
      GL_TEXTURE_COMPARE_MODE, GL_TEXTURE_COMPARE_FUNC, GL_COMPARE_REF_TO_TEXTURE,
      finally to use then in shaders (sampler2DShadow).
      On OpenGLES the GLSL constructs require that we can use "#version 300 es",
      to access sampler2DShadow using texture / textureProj calls. }
    property TextureDepthCompare: Boolean read FTextureDepthCompare;

    { Are GLSL shaders supported. }
    property Shaders: Boolean read FShaders;

    { Use OpenGL fixed-function rendering for ancient OpenGL versions on desktops.
      This rules whole rendering approach.

      When this is @false, you can be sure that these features are supported
      (OpenGL API exposes them, they are not detected as "buggy"):

      @unorderedList(
        @item(Multi-texturing (@link(UseMultiTexturing) is guaranteed to be @true))
        @item(VBO (@link(VertexBufferObject) is guaranteed to be @true))
        @item(Shaders (@link(Shaders) is guaranteed to be @true))
        @item(OpenGL version >= 2.0 is available on desktops.

          Note that when using rcForceModern, we want to have a "core" profile with OpenGL >= 3.3
          (TGLFeatures.ModernVersionMajor, TGLFeatures.ModernVersionMinor).
          And as such when Version_3_3 is @true, you should use OpenGL 3.3 API,
          not API from older OpenGL like 2.x.

          This means that, aside from EnabledFixedFunction boolean,
          you should still check Version_X_Y to avoid using functionality that is deprecated
          and replaced with something else
          (in OpenGL 3.3, TGLFeatures.ModernVersionMajor, TGLFeatures.ModernVersionMinor).
        )
      )

      When this is @true, you should use ancient fixed-function pipeline for all rendering,
      without shaders or VBO.
      In fact, to make it easier, we set Shaders and VertexBufferObject to @false
      in this case (even if in theory one of them could be used, at least in some cases...
      we don't want to maintain too many alternatives for ancient systems,
      we want only one path for ancient systems: all modern stuff disabled).
      This makes Shaders and VertexBufferObject practically useless now:
      they are always negation of EnabledFixedFunction. And this is OK, it means we have
      2 clear approaches to rendering, not a lot of possible combinations to test.

      Note that @link(UseMultiTexturing) may be @true or @false when
      EnableFixedFunction is @true. So we still allow the option to support fixed-function
      with or without multi-texturing.

      When this is @true:

      @unorderedList(
        @item(This forces Gouraud shading.)
        @item(It makes TDrawableImage, DrawPrimitive2D, TCastleRenderUnlitMesh
          use OpenGL fixed-function pipeline.)
        @item(It allows you to use fixed-function pipeline calls in the
          @link(TCastleUserInterface.Render) overrides and other places
          where you can do rendering.)
        @item(It also allows some deprecated rendering features like WindowPos
          to continue to work.)
      )

      Note that on OpenGLES, it must be always @false, since OpenGLES >= 2
      has no fixed-function pipeline, and it guarantees having working shaders and VBO.
    }
    property EnableFixedFunction: Boolean read FEnableFixedFunction;

    { Request specific OpenGL(ES) capabilities at context creation.

      @unorderedList(
        @item(By default we work in automatic mode: @link(rcAutomatic).
          We will use only modern (core, >= 3.3) OpenGL features, if your OpenGL version is sufficiently high.
          But we will fallback sensibly on OpenGL 2.0 or even OpenGL 1.1 if necessary.)

        @item(You can force using only modern OpenGL 3.3 (on desktops) by setting this to @link(rcForceModern).

          You can alternatively select @italic("Run -> Run Parameters -> Force Modern Rendering Context") menu item
          before running any application from CGE editor to test it.
          Or you can pass command-line option @code(--capabilities=force-modern).
        )

        @item(You can force using ancient OpenGL 1.1 (on desktops), only for testing, by setting this to @link(rcForceFixedFunction).

          You can alternatively select @italic("Run -> Run Parameters -> Force Ancient Rendering Context") menu item
          before running any application to test it.
          Or you can pass command-line option @code(--capabilities=force-fixed-function).
        )
      )

      This is a class property and it can only change before OpenGL(ES)
      context is initialized, which means before TCastleWindow.Open
      occurs, which means before @link(GLFeatures) instance is initialized.

      The routines that initialize OpenGL(ES) context, like using wgl (on Windows) or glX (on Unix)
      should look at this setting and honour it.

      Normal code using OpenGL(ES) should not look at this property:
      instead, detect the current OpenGL(ES) capabilities looking at properties of current
      @link(TGLFeatures) instance, like @link(TGLFeatures.Framebuffer), @link(TGLFeatures.Version_4_0) etc.
      This way, we should use modern features both when rcForceFixedFunction and rcAutomatic is set. }
    class property RequestCapabilities: TGLRequestCapabilities
      read FRequestCapabilities write SetRequestCapabilities;

    { Request debug OpenGL(ES) context.
      OpenGL will report a lot of information and errors to log,
      and OpenGL API usage errors will result in immediate exception (with useful stack-trace
      pointing to their usage in CGE).
      This should never be used at production, but it is very useful when developing
      and using OpenGL(ES) API directly.

      See https://www.khronos.org/opengl/wiki/Debug_Output . }
    class property Debug: Boolean read FDebug write SetDebug;

    { Total and current memory available on GPU.
      Call Memory.Refresh whenever needed. }
    property Memory: TGLMemoryInfo read FMemory;

    property MaxViewportDimensions: TVector2Integer read FMaxViewportDimensions;

    { Maximum number of texture units you can safely always use.
      If EnableFixedFunction, this is MaxTextureUnitsFixedFunction,
      otherwise MaxTextureUnitsShaders. }
    function MaxTextureUnits: Cardinal;

    { We should use modern OpenGL enums for format, internal format
      and we have texture swizzle available.

      This means we should use e.g. GL_RG8 and not GL_LUMINANCE_ALPHA.
      See https://www.khronos.org/opengl/wiki/Image_Format .

      To make it always work (e.g. to use grayscale or grayscale+alpha images),
      we really need
      https://www.khronos.org/opengl/wiki/Texture#Swizzle_mask
      https://registry.khronos.org/OpenGL/extensions/ARB/ARB_texture_swizzle.txt
      https://registry.khronos.org/OpenGL/extensions/EXT/EXT_texture_swizzle.txt
      (core extension since 3.3).
    }
    property TextureModernFormatsAndSwizzle: Boolean read FTextureModernFormatsAndSwizzle;

    { Size, in bits, of the red channel of the color buffer. }
    property RedBits: TGLint read FRedBits;
    { Size, in bits, of the green channel of the color buffer. }
    property GreenBits: TGLint read FGreenBits;
    { Size, in bits, of the blue channel of the color buffer. }
    property BlueBits: TGLint read FBlueBits;
    { Size, in bits, of the alpha channel of the color buffer. }
    property AlphaBits: TGLint read FAlphaBits;
    { Size, in bits, of the depth buffer. }
    property DepthBits: TGLint read FDepthBits;
    { Size, in bits, of the stencil buffer. }
    property StencilBits: TGLint read FStencilBits;
    { Do we have double-buffer. }
    property DoubleBuffer: Boolean read FDoubleBuffer;

    { Line width granularity and maximum width. }
    property LineWidth: TVector2 read FLineWidth;

    { Supports glTexParameteri(GL_TEXTURE_xxx, GL_TEXTURE_MAX_LEVEL, ...); }
    property TextureMaxLevel: Boolean read FTextureMaxLevel;

    { Supports glTransformFeedbackVaryings }
    property TransformFeedbackVaryings: Boolean read FTransformFeedbackVaryings;

    { The driver compiles and links shaders on its own threads and can tell
      whether a link has completed without waiting for it
      (GL_ARB_parallel_shader_compile). TGLSLProgram.LinkReady uses it. }
    property ParallelShaderCompile: Boolean read FParallelShaderCompile;

    { Limit on uniforms size in fragment stage.
      See GL_MAX_FRAGMENT_UNIFORM_COMPONENTS
      in https://wikis.khronos.org/opengl/Uniform_(GLSL).
      0 if @link(Shaders) is @false. }
    property MaxFragmentUniformComponents: Cardinal read FMaxFragmentUniformComponents;

    { Limit on uniforms size in vertex stage.
      See GL_MAX_FRAGMENT_UNIFORM_COMPONENTS
      in https://wikis.khronos.org/opengl/Uniform_(GLSL).
      0 if @link(Shaders) is @false. }
    property MaxVertexUniformComponents: Cardinal read FMaxVertexUniformComponents;

    { Maximum number of TSkinNode joints that can be passed in uniforms. }
    function MaxSkinJointsInUniforms: Cardinal;

    { Format for FBO renderbuffer depth attachment, closest to the current
      (on-screen) depth buffer precision. }
    property DepthBufferFormat: TGLenum read FDepthBufferFormat;

    { Best parameters for the depth textures, for glTexImage2D.
      Used for shadow maps, screen-space effects using depth etc.

      Note that "format" parameter for glTexImage2D should always be
      GL_DEPTH_COMPONENT. Don't confuse it with the "internal format"
      which should be DepthTextureInternalFormat. }
    property DepthTextureInternalFormat: TGLenum read FDepthTextureInternalFormat;
    property DepthTextureImageType: TGLenum read FDepthTextureImageType;
  end;

{ Initialize GLVersion and GLFeatures. }
procedure GLInformationInitialize;

var
  GLFeatures: TGLFeatures;

  { Much more verbose logging of current context capabilities in GLInformationInitialize. }
  LogGLInformationVerbose: Boolean = false;

{ Convert a string (like command-line argument) to TGLRequestCapabilities. }
function StrToCapabilities(const S: String): TGLRequestCapabilities;

{$endif read_interface}

{$ifdef read_implementation}

procedure GLInformationInitialize;
begin
  {$ifdef USE_DGL}
  // Do it to initialize glGetString using dglOpenGL
  if GL_LibHandle = nil then
    InitOpenGL;
  ReadOpenGLCore;
  {$endif}

  { Do basic checks, to report with a clear exception if we completely failed
    to initialize OpenGL / OpenGLES / WebGL for whatever reason.
    This should already be reported too by other code, here we just do "sanity
    check". }
  {$ifdef CASTLE_WEBGL}
  if GL = nil then
    raise Exception.Create('WebGL context not initialized');
  {$endif}
  {$ifdef CASTLE_GL_USES_CALLBACKS}
  if not Assigned(glGetString) then
    raise Exception.Create('Failed to load OpenGL(ES) library');
  {$endif}

  FreeAndNil(GLVersion);
  GLVersion := TGLVersion.Create(
    {$ifndef CASTLE_WEBGL} PGLChar {$endif} (glGetString(GL_VERSION)),
    {$ifndef CASTLE_WEBGL} PGLChar {$endif} (glGetString(GL_VENDOR)),
    {$ifndef CASTLE_WEBGL} PGLChar {$endif} (glGetString(GL_RENDERER)));

  FreeAndNil(GLFeatures);
  GLFeatures := TGLFeatures.Create;

  if LogGLInformationVerbose then
    WritelnLogMultiline('Rendering Initialized', GLInformationString)
  else
    WritelnLog('Rendering Initialized', GLInformationStringSummary +
      ' (for more info: LogGLInformationVerbose:=true)');
end;

function TGLFeatures.HasExtension(const Extension: String): Boolean;

  {$if defined(OpenGLES) and not defined(CASTLE_WEBGL)}
  { Based on GLExt unit in FPC.
    This function is missing from GLES header,
    which does not check for extensions presence at all.

    Extension must be non-empty extension name.

    AllExtensions must be as obtained from glGetString(GL_EXTENSIONS) }
  function glext_ExtensionSupported(const Extension, AllExtensions: AnsiString): Boolean;
  var
    start: PAnsiChar;
    where, terminator: PAnsiChar;
  begin
    Assert(Pos(' ', Extension) = 0);
    Assert(Extension <> '');

    if AllExtensions = '' then
    begin
      WritelnWarning('Empty ExtensionsStr. This is either a weird OpenGLES implementation with *no* extensions (glGetString(GL_EXTENSIONS) empty) or a caller mistake, did not get glGetString(GL_EXTENSIONS)');
      Exit(false);
    end;

    start := PAnsiChar(AllExtensions);
    while TRUE do
    begin
      where := StrPos(start, PAnsiChar(extension));
      if where = nil then Break;
      terminator := Pointer(PtrUInt(where) + PtrUInt(Length(extension)));
      {$warnings off} { Stop warning about unportable PtrUInt conversions }
      if (where = start) or (PAnsiChar(Pointer(PtrUInt(where) - PtrUInt(1)))^ = ' ') then
      {$warnings on}
      begin
        if (terminator^ = ' ') or (terminator^ = #0) then
        begin
          Result := TRUE;
          Exit;
        end;
      end;
      start := terminator;
    end;
    Result := FALSE;
  end;
  {$endif}

  {$ifdef USE_DGL}
  { Is given Extension supported by OpenGL.
    AllExtensions is ignored with dglOpenGL. }
  function glext_ExtensionSupported(const Extension, AllExtensions: AnsiString): Boolean;
  begin
    Result := dglCheckExtension(Extension);
  end;
  {$endif}

  {$ifdef CASTLE_WEBGL}
  { For extension name (without GL_ prefix) check is it supported and if yes,
    enable it. }
  function CheckAndEnableExtension(const ExtensionName: String): Boolean;
  var
    ExtensionObj: IJSObject;
  begin
    Result := WebGLExtensions.IndexOf(ExtensionName) <> -1;
    if Result then
    begin
      ExtensionObj := GL.getExtension(ExtensionName);
      if ExtensionObj = nil then
      begin
        WritelnWarning('WebGL', 'Failed to enable extension: ' + ExtensionName);
        Result := false;
      end else
        WritelnLog('WebGL', 'Enabled extension: ' + ExtensionName);
    end;
  end;
  {$endif}

{$ifndef CASTLE_WEBGL}
var
  SupportedExt: AnsiString;
  I: Integer;
{$endif}

begin
  { Catch an often mistake in Extension name. }
  if not IsPrefix('GL_', Extension, false) then
    raise Exception.CreateFmt('Using TGLFeatures.HasExtension with extension name without GL_ prefix: %s', [
      Extension
    ]);

  {$ifdef CASTLE_WEBGL}
  Result := CheckAndEnableExtension(PrefixRemove('GL_', Extension, false));
  {$else}

  if {$ifdef OpenGLES} VersionES_3_0 {$else} Version_3_0 {$endif} then
  begin
    { With new OpenGL, one should use glGetStringi to enumerate over extensions,
      see https://www.khronos.org/opengl/wiki/GLAPI/glGetString }
    for I := 0 to glGetInteger(GL_NUM_EXTENSIONS) - 1 do
    begin
      SupportedExt := PGLChar(glGetStringi(GL_EXTENSIONS, I));
      if SupportedExt = Extension then
      begin
        // WritelnLog('Detected extension as supported: ' + Extension);
        Exit(true);
      end;
    end;
    Result := false;
  end else
  begin
    if SupportedExtensions = '' then
      SupportedExtensions := PAnsiChar(glGetString(GL_EXTENSIONS));
    Result := glext_ExtensionSupported(Extension, SupportedExtensions);
  end;

  {$endif}
end;

function TGLFeatures.AllExtensions: String;
{$ifdef CASTLE_WEBGL}
begin
  Result :=
    Format('%d extensions: ', [WebGLExtensions.Count]) +
    GlueStrings(WebGLExtensions, ' ');
end;
{$else}
var
  NumExtensions: TGLint;
  SupportedExt: AnsiString;
  I: Integer;
begin
  if {$ifdef OpenGLES} VersionES_3_0 {$else} Version_3_0 {$endif} then
  begin
    { Output in this case is a bit richer, since it was natural to implement using
      new OpenGL way to query for extensions. }
    NumExtensions := glGetInteger(GL_NUM_EXTENSIONS);
    Result := Format('%d extensions: ', [NumExtensions]);
    for I := 0 to glGetInteger(GL_NUM_EXTENSIONS) - 1 do
    begin
      SupportedExt := PGLChar(glGetStringi(GL_EXTENSIONS, I));
      Result := Result + Format('(%d) %s ', [I, SupportedExt]);
    end;
  end else
  begin
    if SupportedExtensions = '' then
      SupportedExtensions := PAnsiChar(glGetString(GL_EXTENSIONS));
    Result := SupportedExtensions;
  end;
end;
{$endif}

constructor TGLFeatures.Create;

  {$ifndef OpenGLES}
  { Call glGetFramebufferAttachmentParameteriv that should return a single TGLint.
    But in case of GL_INVALID_ENUM (observed in 2 cases),
    make a warning and return a defalut value.

    2 cases when it's known to fail:

    1. Older ATI Radeon GPUs (reproduced on Michalis hostname: hpek):

        Version string: 3.3.11672 Compatibility Profile Context
        Vendor string: ATI Technologies Inc.
        Renderer: ATI Mobility Radeon HD 4300 Series

      with 32-bit Windows 7. Using

        glGetFramebufferAttachmentParameteriv(GL_DRAW_FRAMEBUFFER,
          GL_FRONT_LEFT, GL_FRAMEBUFFER_ATTACHMENT_RED_SIZE, @FRedBits);

      fails there with GL_INVALID_ENUM.

    2. NVidia on Linux (reproduced on Michalis hosts: guardia, guardia-pika, rattkin):

      NVIDIA GeForce RTX 3050 Ti Laptop GPU/PCIe/SSE2
      and AMD GPU too.

      But only in LCL applications, with GTK 3 and (in Wayland) GTK 2.

      - castle-editor.

      - Lazarus library tester from
        https://github.com/castle-engine/castle-library-model-viewer

      The LCL TOpenGLControl on GTK + Wayland creates some non-typical GL context
      with OpenGL 3.2? (while in general we have OpenGL 4.6 with TCastleWindow).

      Possibly this is caused by GTK allocating the default framebuffer,
      see ScreenFbo comments in castleglimages_rendertotexture.inc?
  }
  function SafeGetFramebufferAttachmentParameter(const Target: TGLenum;
    const Attachment: TGLenum; const Pname: TGLenum; const PnameName: String;
    const Default: TGLint): TGLint;
  var
    ErrorCode: TGLenum;
  begin
    glGetFramebufferAttachmentParameteriv(Target, Attachment, Pname, @Result);
    ErrorCode := glGetError();
    { Observed:
      - GL_INVALID_ENUM with castle-editor
      - GL_INVALID_OPERATION with Lazarus library tester (guardia-pika, rattkin)
      So capture and report anything <> GL_NO_ERROR. }
    if ErrorCode <> GL_NO_ERROR then
    begin
      WritelnWarning(
        'glGetFramebufferAttachmentParameteriv failed with error.' + NL +
        '  Error: %s' + NL +
        '  Call parameters: Target=%d, Attachment=%d, Pname=%s.' + NL +
        '  We continue, assuming reasonable context properties: %d', [
        GLErrorString(ErrorCode),
        Target,
        Attachment,
        PnameName,
        Default
      ]);
      Result := Default;
    end;
  end;
  {$endif}

begin
  inherited;

  {$if not defined(OpenGLES)}
  // handle (desktop) OpenGL
  { Historic note: In the past, we checked OpenGL versions by looking
    at GL_VERSION @italic(and) by checking whether actual entry points
    are available.

      This is important because bad OpenGL implementations
      (like ATI Linux closed drivers) sometimes lie,
      claiming support in the GL version string but actually lacking proper
      function entry points.
      We check the actual presence of entry points (GLExt.Load_GL_version_x_x
      do that).

      We *also* check version string (TGLVersion.AtLeast),
      since OpenGL may have some buggy entry point in case of work-in-progress
      features (not yet advertised in GL version string),
      e.g. Mesa 6.x had such buggy glStencilOpSeparate. This is correct OpenGL
      behavior AFAIK, and we handle it.

    Later:

      With dglOpenGL (our CastleGL) the Version_X_Y just reflect
      whether GL_VERSION is at least X.Y.
      dglOpenGL doesn't have any function to check if all entry points
      for X.Y are defined, it only has "Read_xxx" for 4.x stuff.

      The really bad OpenGL implementations (like ATI Linux closed drivers),
      mentioned in argumentation above,
      are thankfully no longer in wide use.

      Note: The Version_X_Y are somewhat unclear anyway,
      since having core/forward-compatible context
      means we may have version > X.Y, but still not have entry points for X.Y.
      In practice they are always used as "at least X.Y". }
  FVersion_1_2 := GLVersion.AtLeast(1, 2);
  FVersion_1_3 := GLVersion.AtLeast(1, 3);
  FVersion_1_4 := GLVersion.AtLeast(1, 4);
  FVersion_1_5 := GLVersion.AtLeast(1, 5);
  if RequestCapabilities <> rcForceFixedFunction then
  begin
    FVersion_2_0 := GLVersion.AtLeast(2, 0);
    FVersion_2_1 := GLVersion.AtLeast(2, 1);
    FVersion_3_0 := GLVersion.AtLeast(3, 0);
    FVersion_3_1 := GLVersion.AtLeast(3, 1);
    FVersion_3_2 := GLVersion.AtLeast(3, 2);
    FVersion_3_3 := GLVersion.AtLeast(3, 3);
    FVersion_4_0 := GLVersion.AtLeast(4, 0);
  end;
  ReadImplementationProperties;
  ReadExtensions; // using CastleGL unit

  {$elseif defined(CASTLE_WEBGL)}
  // handle WebGL
  FVersionWebGL_2 := GL2 <> nil;
  ReadExtensions; // using CastleInternalWebGL unit

  {$else}
  // handle OpenGLES (usually mobile)

  FVersionES_2_0 := GLVersion.AtLeast(2, 0);
  FVersionES_3_0 := GLVersion.AtLeast(3, 0);
  FVersionES_3_1 := GLVersion.AtLeast(3, 1);
  FVersionES_3_2 := GLVersion.AtLeast(3, 2);

  if not VersionES_2_0 then
    raise Exception.Create('We only support OpenGL ES versions >= 2.0');
  {$endif}

  { Do this as early as possible, which means: after Version_3_2 is defined,
    to debug even errors below in TGLFeatures initialization. }
  if Debug then
    InitializeDebug;

  FNV_multisample_filter_hint := HasExtension('GL_NV_multisample_filter_hint');

  {$ifdef OpenGLES}
  FCLAMP_TO_EDGE := GL_CLAMP_TO_EDGE;
  {$else}
  if Version_1_2 then
    FCLAMP_TO_EDGE := GL_CLAMP_TO_EDGE
  else
    FCLAMP_TO_EDGE := GL_CLAMP;
  {$endif}

  FMaxTextureSize := glGetInteger(GL_MAX_TEXTURE_SIZE);
  if GLVersion.BuggyTextureSizeAbove2048 then
    FMaxTextureSize := Min(FMaxTextureSize, 2048);

  { Querying glGetInteger(GL_MAX_LIGHTS) is deprecated in core profile,
    as it makes sense only for fixed-function.
    Just assume 8 now. }
  FMaxLights := 8;

  FTextureCubeMap := {$ifdef OpenGLES} true
    {$else} Version_1_3
    {$endif};

  if TextureCubeMap then
    FMaxCubeMapTextureSize := glGetInteger(GL_MAX_CUBE_MAP_TEXTURE_SIZE)
  else
    FMaxCubeMapTextureSize := 0;

  { OpenGLES: Since 3.0, https://registry.khronos.org/OpenGL-Refpages/es3.0/html/glTexImage3D.xhtml .
    OpenGL: Since 1.2, https://registry.khronos.org/OpenGL-Refpages/gl4/html/glTexImage3D.xhtml
    (actually they don't show there OpenGL 1.x anymore) }
  FTexture3D :=
    {$if defined(CASTLE_WEBGL)} VersionWebGL_2
    {$elseif defined(OpenGLES)} VersionES_3_0
    {$else} Version_1_2
    {$endif};

  { calculate MaxTexture3DSize, eventually correct Texture3D if buggy }
  if Texture3D then
  begin
    FMaxTexture3DSize := glGetInteger(GL_MAX_3D_TEXTURE_SIZE);
    if MaxTexture3DSize = 0 then
    begin
      FTexture3D := false;
      WritelnLog('OpenGL', 'Buggy OpenGL 3D texture support: reported as supported, but GL_MAX_3D_TEXTURE_SIZE is zero. (Bug may be found on Mesa 7.0.4.)');
    end;
  end else
    FMaxTexture3DSize := 0;

  { All OpenGL and OpenGLES, WebGL commonly define this extension.
    See
    - OpenGLES list
      https://registry.khronos.org/OpenGL/index_es.php#otherextspecs (),
    - Khronos wiki
      https://www.khronos.org/opengl/wiki/Sampler_Object#Anisotropic_filtering
      https://www.khronos.org/opengl/wiki/Ubiquitous_Extension
    - WebGL docs
      https://developer.mozilla.org/en-US/docs/Web/API/EXT_texture_filter_anisotropic }
  FTextureFilterAnisotropic := HasExtension('GL_EXT_texture_filter_anisotropic');
  if TextureFilterAnisotropic then
    FMaxTextureMaxAnisotropy := glGetFloat(GL_MAX_TEXTURE_MAX_ANISOTROPY_EXT)
  else
    FMaxTextureMaxAnisotropy := 0.0;

  FOcclusionQuery :=
    {$if defined(CASTLE_WEBGL)} VersionWebGL_2
    {$elseif defined(OpenGLES)} VersionES_3_0
    {$else} Version_1_5
    {$endif};

  if OcclusionQuery then
  begin
    {$ifdef OpenGLES}
    FOcclusionQueryCounterBits := 32; // just use some sensible default
    {$else}
    glGetQueryiv(GL_SAMPLES_PASSED, GL_QUERY_COUNTER_BITS, @FOcclusionQueryCounterBits);
    {$endif}
  end else
    FOcclusionQueryCounterBits := 0;

  { calculate Framebuffer }
  FFramebuffer :=
    {$ifdef OpenGLES} true // OpenGLES >= 2 or WebGL >= 1.0 -> include FBO
    {$else} Version_3_0 or GL_ARB_framebuffer_object
    {$endif};

  if Framebuffer then
  begin
    FMaxRenderbufferSize := glGetInteger(GL_MAX_RENDERBUFFER_SIZE);
    if MaxRenderbufferSize = 0 then
    begin
      FFramebuffer := false;
      WritelnLog('OpenGL', 'Buggy OpenGL Framebuffer: reported as supported, but GL_MAX_RENDERBUFFER_SIZE is zero. (Bug may be found on Mesa 7.0.4.)');
    end;
  end else
    FMaxRenderbufferSize := 0;

  { - In case of OpenGLES: while OpenGLES 2 includes base FBO,
      only OpenGLES 3 has glBlitFramebuffer.
    - In case of OpenGL: OpenGL 3 core includes both base FBO and glBlitFramebuffer.
    - WebGL 2.0 has blitFramebuffer,
      https://developer.mozilla.org/en-US/docs/Web/API/WebGL2RenderingContext/blitFramebuffer }
  FFramebufferBlit :=
    {$if defined(CASTLE_WEBGL)} VersionWebGL_2
    {$elseif defined(OpenGLES)} VersionES_3_0
    {$else} Version_3_0
    {$endif};

  { Calculate UseMultiTexturing.
    We used to require a couple of extensions for multitexturing:
    - EXT_texture_env_combine
    - ARB_multitexture
    - ARB_texture_env_dot3
    But GL version >= 1.3 is actually required for GL_subtract,
    and includes all above extensions in core.
    It is simpler to just depend on presense in core, and all modern OpenGLs will satisfy this. }
  FUseMultiTexturing := {$ifdef OpenGLES} true
    {$else} Version_1_3
    {$endif};

  if FUseMultiTexturing then
    FMaxTextureUnitsFixedFunction := 2
  else
    FMaxTextureUnitsFixedFunction := 1;

  FFBOMultiSampling := {$ifdef OpenGLES} false
    {$else}
    Framebuffer and
    GL_ARB_texture_multisample and
    (not GLVersion.BuggyFBOMultiSampling)
    {$endif};

  FMultisample :=
    {$ifdef OpenGLES} true
    {$else} Version_1_3 or HasExtension('GL_ARB_multisample')
    {$endif};
  if FMultisample and (glGetInteger(GL_SAMPLE_BUFFERS) <> 0) then
  begin
    FCurrentMultiSampling := glGetInteger(GL_SAMPLES);
    if FCurrentMultiSampling <= 1 then
    begin
      WritelnWarning('MultiSampling', Format('We successfully got multi-sampling buffer, but only %d samples per pixel. This doesn''t make much sense, assuming buggy OpenGL implementation, and anti-aliasing may not work.',
        [CurrentMultiSampling]));
      FCurrentMultiSampling := 1;
    end;
  end else
    FCurrentMultiSampling := 1;

  FPackedDepthStencil :=
    {$if defined(CASTLE_WEBGL)}
      // WebGL 2.0 has packed depth+stencil as a core feature.
      VersionWebGL_2
    {$elseif defined(OpenGLES)}
      HasExtension('GL_OES_packed_depth_stencil')
      // Looks like OpenGLES 3 has always "packed depth stencil" on iOS, required to make FBO creation work.
      {$ifdef iOS} or VersionES_3_0 {$endif}
    // macOS doesn't have GL_EXT_packed_depth_stencil, but FBO creation only works when using packed depth+stencil
    {$else} HasExtension('GL_EXT_packed_depth_stencil') {$ifdef DARWIN} or true {$endif}
    {$endif};

  {$ifndef OpenGLES}
  if Version_3_2 then
  begin
    // check for errors now, as we'll check glGetError later
    CheckGLErrors('before glGetFramebufferAttachmentParameteriv');

    { Read buffer sizes with new OpenGL core
      https://registry.khronos.org/OpenGL-Refpages/gl4/html/glGetFramebufferAttachmentParameter.xhtml
      https://stackoverflow.com/questions/27371067/how-to-query-the-depth-of-the-opengl-stencil-buffer }
    FRedBits := SafeGetFramebufferAttachmentParameter(GL_DRAW_FRAMEBUFFER,
      GL_FRONT_LEFT, GL_FRAMEBUFFER_ATTACHMENT_RED_SIZE, 'RED_SIZE', 8);
    FGreenBits := SafeGetFramebufferAttachmentParameter(GL_DRAW_FRAMEBUFFER,
      GL_FRONT_LEFT, GL_FRAMEBUFFER_ATTACHMENT_GREEN_SIZE, 'GREEN_SIZE', 8);
    FBlueBits := SafeGetFramebufferAttachmentParameter(GL_DRAW_FRAMEBUFFER,
      GL_FRONT_LEFT, GL_FRAMEBUFFER_ATTACHMENT_BLUE_SIZE, 'BLUE_SIZE', 8);
    FAlphaBits := SafeGetFramebufferAttachmentParameter(GL_DRAW_FRAMEBUFFER,
      GL_FRONT_LEFT, GL_FRAMEBUFFER_ATTACHMENT_ALPHA_SIZE, 'ALPHA_SIZE', 8);
    FStencilBits := SafeGetFramebufferAttachmentParameter(GL_DRAW_FRAMEBUFFER,
      GL_STENCIL, GL_FRAMEBUFFER_ATTACHMENT_STENCIL_SIZE, 'STENCIL_SIZE', 8);
    FDepthBits := SafeGetFramebufferAttachmentParameter(GL_DRAW_FRAMEBUFFER,
      GL_DEPTH, GL_FRAMEBUFFER_ATTACHMENT_DEPTH_SIZE, 'DEPTH_SIZE', 24);

    FDoubleBuffer := true; // TODO: any way to query it?
  end else
  {$endif}
  begin
    FRedBits := glGetInteger(GL_RED_BITS);
    FGreenBits := glGetInteger(GL_GREEN_BITS);
    FBlueBits := glGetInteger(GL_BLUE_BITS);
    FAlphaBits := glGetInteger(GL_ALPHA_BITS);
    FStencilBits := glGetInteger(GL_STENCIL_BITS);
    FDepthBits := glGetInteger(GL_DEPTH_BITS);
    {$ifndef OpenGLES}
    FDoubleBuffer := glGetBoolean(GL_DOUBLEBUFFER) <> GL_FALSE;
    {$else}
    FDoubleBuffer := true;
    {$endif}
  end;

  { Calculate FDepthBufferFormat.
    We try to choose format matching the current depth buffer size,
    in particular we try to choose 24-bit (not 16-bit) in case of OpenGLES/WebGL.
    See https://github.com/castle-engine/castle-engine/issues/748 .

    OpenGLES note:
    For FBO renderbuffer, we really need to use the enum with 16 or 24 suffix,
    not the generic GL_DEPTH_COMPONENT.
    Trying to use generic GL_DEPTH_COMPONENT results in FBO incomplete errors
    (tested on Mesa OpenGLES).

    See https://registry.khronos.org/OpenGL/extensions/OES/OES_depth24.txt
    about OES_depth24. }
  {$if defined(CASTLE_WEBGL)}
  if (DepthBits >= 24) and VersionWebGL_2 then
    FDepthBufferFormat := GL_DEPTH_COMPONENT24
  else
    FDepthBufferFormat := GL_DEPTH_COMPONENT16;
  {$elseif defined(OpenGLES)}
  if (DepthBits >= 24) and (VersionES_3_0 or HasExtension('GL_OES_depth24')) then
    FDepthBufferFormat := GL_DEPTH_COMPONENT24
  else
    FDepthBufferFormat := GL_DEPTH_COMPONENT16;
  {$else}
  FDepthBufferFormat := GL_DEPTH_COMPONENT;
  {$endif}

  {$if defined(CASTLE_WEBGL)}
  if VersionWebGL_2 then
  begin
    FDepthTextureInternalFormat := GL_DEPTH_COMPONENT24;
    FDepthTextureImageType := GL_UNSIGNED_INT;
  end else
  begin
    { These values are only used when WEBGL_depth_texture is available with
      WebGL 1 (as only then FTextureDepth can be true,
      if not VersionWebGL_2).
      And WEBGL_depth_texture only allows GL_DEPTH_COMPONENT
      (not sized constants like GL_DEPTH_COMPONENT16/24).
      Both UNSIGNED_SHORT and UNSIGNED_INT are allowed.
      See https://developer.mozilla.org/en-US/docs/Web/API/WEBGL_depth_texture . }
    FDepthTextureInternalFormat := GL_DEPTH_COMPONENT;
    FDepthTextureImageType := GL_UNSIGNED_SHORT;
  end;
  {$elseif defined(OpenGLES)}
  { OpenGLES allows only GL_UNSIGNED_SHORT or GL_UNSIGNED_INT for depth textures.
    See http://www.khronos.org/registry/gles/extensions/OES/OES_depth_texture.txt .
    This was true for OES_depth_texture, looks like it is true for OpenGLES 3.0
    core too, based on "OpenGL ES 3.2 NVIDIA 515.86.01". }
  if VersionES_3_0 then
  begin
    FDepthTextureInternalFormat := GL_DEPTH_COMPONENT24;
    FDepthTextureImageType := GL_UNSIGNED_INT;
  end else
  begin
    FDepthTextureInternalFormat := GL_DEPTH_COMPONENT16;
    FDepthTextureImageType := GL_UNSIGNED_SHORT;
  end;
  {$else}
  FDepthTextureInternalFormat := GL_DEPTH_COMPONENT;
  FDepthTextureImageType := GL_UNSIGNED_BYTE;
  {$endif}

  FShadowVolumesPossible :=
    (StencilBits >= 4) and
    { OpenGLES 2 always has GL_INCR/DECR_WRAP, glStencilOpSeparate:
      see bottom table at https://registry.khronos.org/OpenGL-Refpages/es3.0/html/glStencilOpSeparate.xhtml }
    {$ifdef OpenGLES} true
    {$else} Version_2_0
    {$endif};

  FTextureNonPowerOfTwo :=
    {$ifdef OpenGLES} true
    {$else} Version_2_0 or HasExtension('GL_ARB_texture_non_power_of_two')
    {$endif};

  FTextureCompression := [];

  {$ifndef OpenGLES}
  { OpenGL 1.3 introduced glCompressedTexImage2D in core.
    To keep things simple, we don't support compressed textures with older OpenGLs
    by looking at GL_ARB_texture_compression. }
  if Version_1_3 then
  {$endif}
  begin
    { See http://stackoverflow.com/questions/9148795/android-opengl-texture-compression
      and http://developer.android.com/guide/topics/graphics/opengl.html
      for possible GPU extensions for compression formats. }

    if HasExtension('GL_OES_texture_compression_S3TC') or
       HasExtension('GL_EXT_texture_compression_s3tc') or
       HasExtension('GL_NV_texture_compression_s3tc') then
      FTextureCompression := TextureCompression + [
        tcDxt1_RGB, tcDxt1_RGBA, tcDxt3, tcDxt5];

    if HasExtension('GL_EXT_texture_compression_dxt1') then
      FTextureCompression := TextureCompression + [tcDxt1_RGB, tcDxt1_RGBA];
    if HasExtension('GL_EXT_texture_compression_dxt3') then
      FTextureCompression := TextureCompression + [tcDxt3];
    if HasExtension('GL_EXT_texture_compression_dxt5') then
      FTextureCompression := TextureCompression + [tcDxt5];

    if HasExtension('GL_IMG_texture_compression_pvrtc') then
      FTextureCompression := TextureCompression + [
        tcPvrtc1_4bpp_RGB,
        tcPvrtc1_2bpp_RGB,
        tcPvrtc1_4bpp_RGBA,
        tcPvrtc1_2bpp_RGBA];

    if HasExtension('GL_IMG_texture_compression_pvrtc2') then
      FTextureCompression := TextureCompression + [
        tcPvrtc2_4bpp,
        tcPvrtc2_2bpp];

    if HasExtension('GL_AMD_compressed_ATC_texture') or
       HasExtension('GL_ATI_texture_compression_atitc') then
      FTextureCompression := TextureCompression + [
        tcATITC_RGB,
        tcATITC_RGBA_ExplicitAlpha,
        tcATITC_RGBA_InterpolatedAlpha];

    if HasExtension('GL_OES_compressed_ETC1_RGB8_texture') then
      FTextureCompression := TextureCompression + [tcETC1];

    if HasExtension('GL_KHR_texture_compression_astc_ldr') or
       HasExtension('GL_KHR_texture_compression_astc_hdr') then
      FTextureCompression := TextureCompression + [
        tcASTC_4x4_RGBA,
        tcASTC_5x4_RGBA,
        tcASTC_5x5_RGBA,
        tcASTC_6x5_RGBA,
        tcASTC_6x6_RGBA,
        tcASTC_8x5_RGBA,
        tcASTC_8x6_RGBA,
        tcASTC_8x8_RGBA,
        tcASTC_10x5_RGBA,
        tcASTC_10x6_RGBA,
        tcASTC_10x8_RGBA,
        tcASTC_10x10_RGBA,
        tcASTC_12x10_RGBA,
        tcASTC_12x12_RGBA,
        tcASTC_4x4_SRGB8_ALPHA8,
        tcASTC_5x4_SRGB8_ALPHA8,
        tcASTC_5x5_SRGB8_ALPHA8,
        tcASTC_6x5_SRGB8_ALPHA8,
        tcASTC_6x6_SRGB8_ALPHA8,
        tcASTC_8x5_SRGB8_ALPHA8,
        tcASTC_8x6_SRGB8_ALPHA8,
        tcASTC_8x8_SRGB8_ALPHA8,
        tcASTC_10x5_SRGB8_ALPHA8,
        tcASTC_10x6_SRGB8_ALPHA8,
        tcASTC_10x8_SRGB8_ALPHA8,
        tcASTC_10x10_SRGB8_ALPHA8,
        tcASTC_12x10_SRGB8_ALPHA8,
        tcASTC_12x12_SRGB8_ALPHA8 ];
  end;

  SupportedTextureCompressionKnown := true;
  SupportedTextureCompression := TextureCompression;

  FVertexBufferObject := {$ifdef OpenGLES} true
    {$else} Version_1_5 and not GLVersion.BuggyVBO
    {$endif};

  FBlendConstant := {$ifdef OpenGLES} true
    {$else}
    { OpenGL 1.4 has GL_CONSTANT_ALPHA, glBlendColor is available since 1.2. }
    Version_1_4
    {$endif};

  FTextureFloat :=
    {$if defined(CASTLE_WEBGL)}
      { With WebGL >= 2: no need for any extension, according to tests and to
        https://developer.mozilla.org/en-US/docs/Web/API/OES_texture_float :
        """Note: This extension is only available to WebGL1 contexts.
        In WebGL2, the functionality of this extension is available on the WebGL2
        context by default.
        """ }
      VersionWebGL_2 or HasExtension('GL_OES_texture_float')
    {$elseif defined(OpenGLES)}
      { With OpenGL ES >= 3.0: no need for any extension,
        https://en.wikipedia.org/wiki/OpenGL_ES says:
        """greatly enhanced texturing functionality including guaranteed
        support for floating point textures...""" }
      VersionES_3_0 or HasExtension('GL_OES_texture_float')
    {$else}
      (HasExtension('GL_ATI_texture_float') or HasExtension('GL_ARB_texture_float'))
      { OpenGL 3.0 has float textures guaranteed to be available in "core".
        See https://registry.khronos.org/OpenGL/specs/gl/glspec30.pdf
        listing "New Features" in 3.0.
        Testcase: OpenGL on macOS Tahoe, has OpenGL 4.1 that doesn't
        advertise GL_ARB_texture_float but supports them. }
      or Version_3_0
    {$endif};

  FTextureFloatLinear := FTextureFloat and (
    {$if defined(CASTLE_WEBGL)} HasExtension('GL_OES_texture_float_linear')
    {$elseif defined(OpenGLES)} HasExtension('GL_OES_texture_float_linear')
    {$else} true
    {$endif}
  );

  FTextureDepth :=
    {$if defined(CASTLE_WEBGL)}
      { https://developer.mozilla.org/en-US/docs/Web/API/WEBGL_depth_texture
        says that this functionality is part of core in WebGL 2.0. }
      VersionWebGL_2 or HasExtension('GL_WEBGL_depth_texture')
    {$elseif defined(OpenGLES)} VersionES_3_0
    {$else} Version_1_4 or HasExtension('GL_ARB_depth_texture')
    {$endif};

  FTextureDepthCompare :=
    { https://developer.mozilla.org/en-US/docs/Web/API/WebGLRenderingContext/texParameter
      says TEXTURE_COMPARE_FUNC, TEXTURE_COMPARE_MODE are since WebGL 2.0. }
    {$if defined(CASTLE_WEBGL)} VersionWebGL_2
    { Note that we don't look at GL_EXT_shadow_samplers, we need GLSL "300 es" anyway
      to access shadow samplers from GLSL. }
    {$elseif defined(OpenGLES)} VersionES_3_0
    {$else} Version_1_4 or HasExtension('GL_ARB_shadow')
    {$endif};

  if FTextureDepthCompare and (not FTextureDepth) then
  begin
    WritelnWarning('OpenGL(ES) feature TextureDepthCompare is not possible without TextureDepth, fixing');
    FTextureDepthCompare := false;
  end;

  FShaders := {$ifdef OpenGLES} true
    {$else} Version_2_0
    {$endif};

  FEnableFixedFunction :=
    {$ifdef OpenGLES} false
    {$else}
    (not UseMultiTexturing) or
    (not Shaders) or
    // checking for VertexBufferObject also makes sure that BuggyVBO = false
    (not VertexBufferObject)
    {$endif};

  { Right now, EnableFixedFunction is actually synchronized with Shaders and VertexBufferObject.
    When not EnableFixedFunction, everything should fall to rendering using ancient way. }
  if EnableFixedFunction then
  begin
    FShaders := false;
    FVertexBufferObject := false;
  end;

  // RequestCapabilities = rcForceFixedFunction overrides above detection
  if RequestCapabilities = rcForceFixedFunction then
  begin
    {$ifdef OpenGLES}
    raise Exception.Create('Requested deprecated fixed-function approach, but this is an OpenGLES >= 2.0 context. Cannot use fixed-function.');
    {$else}
    if Version_3_1 and not HasExtension('GL_ARB_compatibility') then
      raise Exception.Create('Requested deprecated fixed-function approach, but this is a modern context without compatibility (ARB_compatibility). Cannot use fixed-function.');
    {$endif}

    FEnableFixedFunction := true;
    FShaders := false;
    FVertexBufferObject := false;
  end;

  Assert(EnableFixedFunction = (not Shaders));
  Assert(EnableFixedFunction = (not VertexBufferObject));

  { We do not look at GL_MAX_VERTEX_TEXTURE_IMAGE_UNITS,
    which is usually much smaller (may even be 0).
    But most of our texture uses do not access the texture from the vertex shader,
    only fragment shader.

    Note: we read this only if shaders are supported (OpenGL 2.0),
    otherwise GL_MAX_TEXTURE_IMAGE_UNITS is invalid enum for older OpenGL. }
  if Shaders then
    FMaxTextureUnitsShaders := glGetInteger(GL_MAX_TEXTURE_IMAGE_UNITS);

  FVertexArrayObject := {$ifdef OpenGLES} false {$else} (not EnableFixedFunction) and Version_3_0 {$endif};

  { Calculate MaxClipPlanes.
    The logic follows various approaches to clip planes in TShader.EnableClipPlane. }
  {$ifndef OpenGLES}
  if EnableFixedFunction or (not Version_3_0) then
    FMaxClipPlanes := glGetInteger(GL_MAX_CLIP_PLANES)
  else
    FMaxClipPlanes := glGetInteger(GL_MAX_CLIP_DISTANCES);
  {$else}
  { Any value is in theory correct for OpenGLES.
    The only limit is number of varying variables we can pass from vertex
    to fragment shader, and fragment code speed.
    With OpenGLES 2, the clipping requires
    passing data to the fragment shader, and discarding fragments there.

    We set 8, as it seems reasonable, and is the minimal guaranteed value
    of GL_MAX_CLIP_DISTANCES. }
  FMaxClipPlanes := 8;
  {$endif}

  FMaxViewportDimensions := glGetInteger2(GL_MAX_VIEWPORT_DIMS);

  FTextureModernFormatsAndSwizzle :=
    { when EnableFixedFunction, so we don't use shaders, don't rely
      on "texture swizzle" that only affects texture reading from GLSL. }
    (not EnableFixedFunction) and
    (
      {$ifndef OpenGLES} Version_3_3 or {$endif}
      HasExtension('GL_ARB_texture_swizzle') or
      HasExtension('GL_EXT_texture_swizzle')
    );

  {$ifdef CASTLE_WEBGL}
  if TextureModernFormatsAndSwizzle then
    WritelnLog('WebGL *with* texture swizzle support detected. This is surprising, but good! Please report your environment (web browser version, OS, CPU) so that we can adapt CGE to this.');
  {$endif}

  {$ifndef OpenGLES}
  // set LineWidth to some reasonable default when it cannot be queried on old OpenGL
  if not Version_2_0 then
    FLineWidth := Vector2(1, 8)
  else
  {$endif}
  begin
    FLineWidth := glGetFloat2(GL_ALIASED_LINE_WIDTH_RANGE);
  end;

  FTextureMaxLevel :=
    {$if defined(CASTLE_WEBGL)} VersionWebGL_2
    {$elseif defined(OpenGLES)} VersionES_3_0
    {$else} Version_1_2
    {$endif};

  FTransformFeedbackVaryings :=
    {$if defined(CASTLE_WEBGL)} VersionWebGL_2
    {$elseif defined(OpenGLES)} VersionES_3_0
    {$else} Version_3_0 and Shaders
    {$endif};

  {$if defined(CASTLE_WEBGL) or defined(OpenGLES)}
  FParallelShaderCompile := false;
  {$else}
  FParallelShaderCompile := Shaders and
    HasExtension('GL_ARB_parallel_shader_compile') and
    Assigned(glMaxShaderCompilerThreadsARB);
  { Let the driver use as many threads as it likes:
    $FFFFFFFF means the implementation-specific maximum
    (the default is implementation-dependent). }
  if FParallelShaderCompile then
    glMaxShaderCompilerThreadsARB($FFFFFFFF);
  {$endif}

  if Shaders then
  begin
    FMaxFragmentUniformComponents := glGetInteger(GL_MAX_FRAGMENT_UNIFORM_COMPONENTS);
    FMaxVertexUniformComponents := glGetInteger(GL_MAX_VERTEX_UNIFORM_COMPONENTS);
  end else
  begin
    FMaxFragmentUniformComponents := 0;
    FMaxVertexUniformComponents := 0;
  end;

  // set GLFeatures singleton, TGLMemoryInfo.Create and TGLMemoryInfo.Refresh depend on it
  GLFeatures := Self;

  FMemory := TGLMemoryInfo.Create;

  if (RequestCapabilities = rcForceModern) and EnableFixedFunction then
    raise Exception.Create('Requested modern context, but it was detected that we have to use fixed-function. We failed to really get modern context.');

  CheckGLErrors('End of TGLFeatures.Create');
end;

destructor TGLFeatures.Destroy;
begin
  FreeAndNil(FMemory);
end;

function TGLFeatures.MaxTextureUnits: Cardinal;
begin
  if EnableFixedFunction then
    { Note doing
        Result := Min(MaxTextureUnitsFixedFunction, MaxTextureUnitsShaders)
      would not be OK, since then a GPU that cannot do shaders would not
      be able to use textures at all. }
    Result := MaxTextureUnitsFixedFunction
  else
    Result := MaxTextureUnitsShaders;
end;

const
  SCannotChangeAfterContextInitialized = 'You cannot change "%s" once rendering context is already initialized.' + NL +
    NL +
    'You can only change it before TCastleWindow.Open and before TCastleApplication.OnInitialize. In usual applications, put it in "initialization" of unit like GameInitialize that creates TCastleWindow.';

class procedure TGLFeatures.SetRequestCapabilities(const Value: TGLRequestCapabilities);
begin
  if FRequestCapabilities <> Value then
  begin
    { Reason why you cannot change it after context is initialized:

      1. Cannot change to rcForceFixedFunction:

         Otherwise creating OpenGL context could
         initialize early some resources for modern pipeline,
         e.g. RenderLoadingBackground would initialize TDrawableImage shaders.
         Setting EnableFixedFunction to true later, and disabling shaders,
         would put us in a weird state -- some TDrawableImage
         shader could be enabled,
         and it couldn't be disabled (because InternalSetCurrentProgram
         now thinks that shaders are not available).

         It is more reliable to guarantee that EnableFixedFunction
         is constant once OpenGL(ES) context is open.
         So e.g. if EnableFixedFunction=true, you can be 100% certain
         that no shaders are enabled, because they are disabled from the start.

      2. Cannot change to rcForceModern:

         Naturally, rcForceModern is applied at context creation,
         so it would be useless to set it later.
    }
    if GLFeatures <> nil then
      raise Exception.CreateFmt(SCannotChangeAfterContextInitialized, ['TGLFeatures.SetRequestCapabilities']);
    FRequestCapabilities := Value;
  end;
end;

class procedure TGLFeatures.SetDebug(const Value: Boolean);
begin
  if FDebug <> Value then
  begin
    if GLFeatures <> nil then
      raise Exception.CreateFmt(SCannotChangeAfterContextInitialized, ['TGLFeatures.Debug']);
    FDebug := Value;
  end;
end;

function TGLFeatures.MaxSkinJointsInUniforms: Cardinal;
const
  // very rough estimation of the rest of uniforms
  OtherUniformsSize = 4 * 20;
begin
  if MaxVertexUniformComponents < OtherUniformsSize then
    Result := 0
  else
  begin
    Result := (MaxVertexUniformComponents - OtherUniformsSize)
      { each joint is mat4 uniform }
      div 16;
    { Cap at 128, avoids conan Skin (testcase from Aaon) failing with
      "Internal error: assembly compile error for vertex shader at offset 1832:"
      at "NVIDIA GeForce RTX 3050 Ti Laptop GPU/PCIe/SSE2". }
    MinVar(Result, 128);
  end;
end;

{ TGLMemoryInfo -------------------------------------------------------------- }

constructor TGLMemoryInfo.Create;
begin
  inherited;
  ExtensionNVidia := GLFeatures.HasExtension('GL_NVX_gpu_memory_info');
  ExtensionATI := GLFeatures.HasExtension('GL_ATI_meminfo');
  Refresh;
end;

procedure TGLMemoryInfo.Refresh;
const
  { From https://registry.khronos.org/OpenGL/extensions/NVX/NVX_gpu_memory_info.txt }
  GL_GPU_MEMORY_INFO_DEDICATED_VIDMEM_NVX   = $9047;
  GL_GPU_MEM_INFO_TOTAL_AVAILABLE_MEM_NVX   = $9048;
  GL_GPU_MEM_INFO_CURRENT_AVAILABLE_MEM_NVX = $9049;
  { From https://registry.khronos.org/OpenGL/extensions/ATI/ATI_meminfo.txt }
  GL_VBO_FREE_MEMORY_ATI          = $87FB;
  GL_TEXTURE_FREE_MEMORY_ATI      = $87FC;
  GL_RENDERBUFFER_FREE_MEMORY_ATI = $87FD;
{$ifndef CASTLE_WEBGL}
var
  FreeMemory: TVector4Integer;
{$endif}
begin
  // see http://nasutechtips.blogspot.com/2011/02/how-to-get-gpu-memory-size-and-usage-in.html

  // http://developer.download.nvidia.com/opengl/specs/GL_NVX_gpu_memory_info.txt
  if ExtensionNVidia then
  begin
    DedicatedVideoMemory := glGetInteger(GL_GPU_MEMORY_INFO_DEDICATED_VIDMEM_NVX);
    TotalAvailableMemory := glGetInteger(GL_GPU_MEM_INFO_TOTAL_AVAILABLE_MEM_NVX);
    CurrentAvailableVideoMemory := glGetInteger(GL_GPU_MEM_INFO_CURRENT_AVAILABLE_MEM_NVX);
  end;

  {$ifndef CASTLE_WEBGL}
  // https://www.khronos.org/registry/OpenGL/extensions/ATI/ATI_meminfo.txt
  if ExtensionATI then
  begin
    if GLFeatures.VertexBufferObject then
    begin
      glGetIntegerv(GL_VBO_FREE_MEMORY_ATI, @FreeMemory);
      VboFreeMemory := FreeMemory[0];
    end;

    glGetIntegerv(GL_TEXTURE_FREE_MEMORY_ATI, @FreeMemory);
    TextureFreeMemory := FreeMemory[0];

    if GLFeatures.Framebuffer then
    begin
      glGetIntegerv(GL_RENDERBUFFER_FREE_MEMORY_ATI, @FreeMemory);
      RenderbufferFreeMemory := FreeMemory[0];
    end;
  end;
  {$endif}
end;

function TGLMemoryInfo.LessTextureMemoryThan(const RequiredMemoryKb: Integer): Boolean;
begin
  if CurrentAvailableVideoMemory <> 0 then
    Result := CurrentAvailableVideoMemory < RequiredMemoryKb
  else
  if TextureFreeMemory <> 0 then
    Result := TextureFreeMemory < RequiredMemoryKb
  else
    // unknown memory, assume old GPU with low memory
    Result := true;
end;

{ global routines --------------------------------------------------------------------- }

function StrToCapabilities(const S: String): TGLRequestCapabilities;
begin
  for Result := Low(Result) to High(Result) do
    if SameText(CapabilitiesStr[Result], S) then
      Exit;
  raise Exception.CreateFmt('Invalid capabilities name "%s"', [S]);
end;

{$endif read_implementation}
