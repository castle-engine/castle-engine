#!/usr/bin/env bash
set -euxo pipefail

# ----------------------------------------------------------------------------
# Pack Castle Game Engine release (source + binaries).
#
# Call with 3 arguments: PACK_FORMAT OS CPU
#
# - PACK_FORMAT is a comma-separated list of: zip, innosetup, 7z, tarxz, tar
#
# - OS and CPU are the target for which to build everything,
#   names matching CGE build tool and FPC.
#
# Example:
#
#     ./pack_release.sh zip linux x86_64
#     ./pack_release.sh zip win64 x86_64
#     ./pack_release.sh innosetup win64 x86_64
#
# Hint: To get the current OS/CPU, you can ask FPC,
# like $(fpc -iTO) and $(fpc -iTP). That's the advantage of following
# in CGE naming the same convention as FPC.
#
# Optionally define CGE_PACK_BUNDLE=yes for a special behavior:
# - The generated archive will be named -bundle
# - We will download fpc-OS-CPU.zip from https://github.com/castle-engine/castle-fpc/
#   and we will unpack it and distribute along with CGE
#
# Optionally define APPLE_BUNDLE_NOTARIZE to a script that notarizes macOS app bundle
# (and signs main executable inside it, it should not be signed again with
# SIGN_EXECUTABLES).
#
# Optionally define SIGN_EXECUTABLES to a script that signs executables
# accepting multiple filenames or directory names as parameters.
# This can be used to sign executables on macOS and Windows,
# it will work with both windows/sign_executables and apple/sign_executables
# from https://github.com/castle-engine/castle-build-ci/ .
#
# Uses bash strict mode, see http://redsymbol.net/articles/unofficial-bash-strict-mode/
# (but without IFS modification, deliberately, we want to split on space).
#
# Requires a few Unix utilities, like
# - make, sed
# - and fpc, lazbuild on $PATH
#
# Works on
# - Linux
# - Windows (with Cygwin, MSYS2, Git Bash...)
#   Note: We assume that tools that understand Unix paths
#   (like "cp" from Cygwin, MSYS2, Git Bash) are first on $PATH,
#   before equivalent tools in FPC (from old MinGW version).
#   A simple solution to make sure it's true is to execute
#     export PATH="/bin:$PATH"
#   in shell right before this script.
# - FreeBSD (install GNU make and GNU sed)
# - macOS (install GNU sed from Homebrew)
# ----------------------------------------------------------------------------

# -----------------------------------------------------------------------
# Adjust MSys2, in case this runs inside MSys2 (like in GitHub Actions runner).

# Avoid MSys2 path conversion, as we pass parameters that look like Unix paths.
# See .github/workflows/use_cygpath_not_msys_automatic_conversions.md
# for explanation.
export MSYS2_ENV_CONV_EXCL='*'
export MSYS2_ARG_CONV_EXCL='*'
export MSYS_NO_PATHCONV=1

# ----------------------------------------------------------------------------
# Define global variables

OUTPUT_DIRECTORY=$(pwd)
if which cygpath.exe > /dev/null; then
  OUTPUT_DIRECTORY="$(cygpath --mixed "${OUTPUT_DIRECTORY}")"
fi

VERBOSE=true

ORIGINAL_CASTLE_ENGINE_PATH="${CASTLE_ENGINE_PATH}"

# Deal with temporary dir -------------------------------------------------

# Calculate temporary directory, where we will put all the temporary files
# during packing.
#
# Notes:
# - We make it unique, using process ID, just in case multiple jobs run in parallel.
# - This cannot be subdirectory of CI workspace (like ${GITHUB_WORKSPACE})
#   as then we'll have "cp -R ..." fail "we cannot copy directory into itself".
# - To clean it up, we use bash trap.
TEMP_PARENT="/tmp/castle-engine-release-$$/"

cleanup_temp ()
{
  echo "Cleaning up temporary dir ${TEMP_PARENT}"

  # rm seems to sometimes fail with "rm: fts_read failed: No such file
  # or directory" on GH hosted windows runner, so ignore errors.
  rm -Rf "${TEMP_PARENT}" || true
}

trap cleanup_temp EXIT

# ----------------------------------------------------------------------------
# Define functions

# Read and check command-line parameters, set global variables PACK_FORMAT, OS, CPU.
parse_parameters ()
{
  if [ $# -lt 3 ]; then
    echo 'pack_release: Requires 3 arguments: PACK_FORMAT OS CPU'
    exit 1
  fi

  PACK_FORMAT="$1"
  OS="$2"
  CPU="$3"

  # early check that $PACK_FORMAT is valid
  for ONE_PACK_FORMAT in ${PACK_FORMAT//,/ }; do
    case "${ONE_PACK_FORMAT}" in
      zip|innosetup|7z|tarxz|tar) ;;
      *) echo "pack_release: Invalid format ${ONE_PACK_FORMAT}"; exit 1 ;;
    esac
  done
}

# Require building release with latest stable FPC, as supported by CGE,
# see https://castle-engine.io/supported_compilers.php .
check_fpc_version ()
{
  local FPC_VERSION
  FPC_VERSION=$(fpc -iV | tr -d '\r')
  echo "FPC version: ${FPC_VERSION}"

  local REQUIRED_FPC_VERSION='3.2.2'
  # Raspberry Pi and macOS need now FPC from fixes_3_2 branch,
  # which is 3.2.5 now, see
  # https://github.com/castle-engine/castle-fpc/blob/master/build_fpc
  local REQUIRED_FPC_VERSION_2='3.2.5'

  if [[ "${CASTLE_PACK_DISABLE_FPC_VERSION_CHECK:-}" != 'true' ]]; then
    if [[ "${FPC_VERSION}" != "${REQUIRED_FPC_VERSION}" && \
          "${FPC_VERSION}" != "${REQUIRED_FPC_VERSION_2}" \
       ]]; then
      echo "pack_release: Expected FPC version ${REQUIRED_FPC_VERSION} or ${REQUIRED_FPC_VERSION_2}, but got ${FPC_VERSION}"
      exit 1
    fi
  fi
}

# Require building release with a supported Lazarus (also LCL, lazbuild) version.
# See https://castle-engine.io/supported_compilers.php .
check_lazarus_version ()
{
  # Note that we have to remove lines "using config file", since "lazbuild --version"
  # can answer something like
  #   using config file /Users/jenkins/installed/fpclazarus/fpc322-lazfixes30/lazarus/lazarus.cfg
  #   3.5

  local LAZARUS_VERSION
  LAZARUS_VERSION=$(lazbuild --version | grep --invert-match 'using config file' | tr -d '\r')
  echo "Lazarus version: ${LAZARUS_VERSION}"

  if [[ "${LAZARUS_VERSION}" != '3.2' && \
        "${LAZARUS_VERSION}" != '3.4' && \
        "${LAZARUS_VERSION}" != '3.5' && \
        "${LAZARUS_VERSION}" != '3.6' && \
        "${LAZARUS_VERSION}" != '3.7' && \
        "${LAZARUS_VERSION}" != '4.4' && \
        "${LAZARUS_VERSION}" != '4.8' ]]; then
    echo "pack_release: Incorrect Lazarus version to pack release, we have ${LAZARUS_VERSION}"
    exit 1
  fi

  # To avoid https://gitlab.com/freepascal.org/lazarus/lazarus/-/merge_requests/291
  # we need Lazarus >= 3.5 on macOS.
  if [[ "$(uname -s)" = 'Darwin' ]]; then
    if [[ "${LAZARUS_VERSION}" != '3.5' && \
          "${LAZARUS_VERSION}" != '3.6' && \
          "${LAZARUS_VERSION}" != '3.7' && \
          "${LAZARUS_VERSION}" != '4.4' && \
          "${LAZARUS_VERSION}" != '4.8' ]]; then
      echo "pack_release: macOS: Incorrect Lazarus version to pack release, we have ${LAZARUS_VERSION}"
      exit 1
    fi
  fi
}

# Detect some platform-dependent variables
detect_platform ()
{
  if which make.exe > /dev/null; then
    HOST_EXE_EXTENSION='.exe'
  else
    HOST_EXE_EXTENSION=''
  fi
  echo "Host exe extension: '${HOST_EXE_EXTENSION}' (should be empty on Unix, '.exe' on Windows)"

  MAKE='make'
  FIND='find'
  SED='sed'

  if which cygpath.exe > /dev/null; then

    # If we're inside Cygwin/MSYS2 (despite the name, cygpath also is in MSYS2,
    # and this is the case on GH hosted runner), then we want to use Cygwin/MSYS2
    # tools. They will call bash properly, and our "make" must be able to call
    # e.g. "tools/build-tool/castle-engine_compile.sh".
    #
    # We don't want to use Embarcadero's make (we need GNU make).
    #
    # we don't want to use FPC make (FPC on Windows is distributed with
    # GNU make 3.8, from MinGW).

    if [[ -f /bin/make ]]; then
      MAKE='/bin/make'
    else
      if which mingw32-make > /dev/null; then
        MAKE='mingw32-make'
      fi
    fi

    # On Cygwin/MSYS2, make sure to use Cygwin/MSYS2's find, not the one from Windows
    FIND='/bin/find'
  fi

  if [[ "$(uname -s)" = 'FreeBSD' ]]; then
    MAKE='gmake'
    SED='gsed'
  fi

  if [[ "$(uname -s)" = 'Darwin' ]]; then
    SED='gsed'
    FIND='gfind'
  fi

  # for debugging, output versions of tools
  echo "Using make: ${MAKE} $(${MAKE} --version | head -n 1)"
  echo "Using find: ${FIND} $(${FIND} --version | head -n 1)"
  echo "Using sed: ${SED} $(${SED} --version | head -n 1)"
}

# Pass each exe in $@ to codesign on Windows or macOS.
#
# Exception: do not pass the *main* exe inside each Apple bundle,
# as this will be handled by APPLE_BUNDLE_NOTARIZE script.
# Pass here other (non-main) executables in a bundle, and every other exe.
sign_executables ()
{
  if [[ -n "${SIGN_EXECUTABLES:-}" ]]; then
    "${SIGN_EXECUTABLES}" "$@"
  fi
}

# Compile build tool (castle-engine executable), put it on $PATH .
# Makes it for the *host* OS/CPU, so it's e.g. castle-engine Linux binary
# if we run on Linux, even if we're cross-compiling for Windows.
prepare_build_tool ()
{
  if [[ "${VERBOSE}" != 'true' ]]; then
    CASTLE_FPC_OPTIONS="-vi-"
  fi

  cd "${CASTLE_ENGINE_PATH}"
  tools/build-tool/castle-engine_compile.sh
  local BIN_TEMP_PATH="${TEMP_PARENT}bin/"
  mkdir -p "${BIN_TEMP_PATH}"
  # Below move, not copy, the castle-engine[.exe] binary.
  # This way we avoid packaging host-specific castle-engine[.exe] binary,
  # e.g. we don't want to package Linux castle-engine into Windows release
  # just because we built it on Linux.
  mv "tools/build-tool/castle-engine${HOST_EXE_EXTENSION}" "${BIN_TEMP_PATH}"
  export PATH="${BIN_TEMP_PATH}:${PATH}"

  # sanity checks
  if ! which castle-engine > /dev/null; then
    echo "pack_release: After installing CGE build tool, we still cannot find it on $PATH"
    exit 1
  fi
  FOUND_CGE_BUILD_TOOL="$(which castle-engine${HOST_EXE_EXTENSION})"
  # remove double slashes, may happen in which output because the $PATH component we added ends with slash
  FOUND_CGE_BUILD_TOOL="$(echo -n "${FOUND_CGE_BUILD_TOOL}" | ${SED} -e 's|//|/|' -)"
  EXPECTED_CGE_BUILD_TOOL="${BIN_TEMP_PATH}castle-engine${HOST_EXE_EXTENSION}"
  if [[ "${FOUND_CGE_BUILD_TOOL}" != "${EXPECTED_CGE_BUILD_TOOL}" ]]; then
    echo "pack_release: Unexpected CGE build tool on \$PATH: found ${FOUND_CGE_BUILD_TOOL}, expected ${EXPECTED_CGE_BUILD_TOOL}"
    exit 1
  fi
}

# Calculate $CGE_VERSION
calculate_cge_version ()
{
  CGE_VERSION="$(castle-engine --version | awk '{print $2}' | tr -d '\r')"
  echo "Detected CGE version ${CGE_VERSION}"
}

# Call lazbuild $@.
# If it fails, try again.
#
# Workarounds lazbuild crashes with Lazarus 1.8,
# at least for Win32/i386 (when using cross-compiler from Linux/x86_64):
#   $0000000000563D4A line 1220 of ideexterntoolintf.pas
#   $00000000005AB34E line 590 of exttools.pas
#   $00000000005B0061 line 1525 of exttools.pas
#   $00000000005B15DE line 1814 of exttools.pas
lazbuild_twice ()
{
  if ! lazbuild "$@"; then
    echo 'lazbuild failed, trying again'
    lazbuild "$@"
  fi
}

# unzip $@
do_unzip ()
{
  # Using -q avoids long output in CI logs.
  unzip -q "$@"
}

# Download URL $1 into filename $2.
download ()
{
  # prefer wget, downloading using curl releases from GH like
  #   curl https://github.com/castle-engine/castle-fpc/releases/download/snapshot/fpc-win64-x86_64.zip
  #   curl https://github.com/castle-engine/castle-engine/releases/download/v7.0-alpha.3/castle-engine-7.0-alpha.3-darwin-x86_64.zip
  # seems to fail (with no relevant message, also in -v, curl just stops
  # downloaded nothing).

  if which wget > /dev/null 2>&1; then
    # Using --progress=bar:force:noscroll looks nicer in CI logs.
    wget  --progress=bar:force:noscroll \
      "$1" --output-document "$2"
  else
    curl "$1" > "$2"
  fi
}

# Download another repository from GitHub, compile with current build tool,
# move result to $3 .
# Assumes $CASTLE_BUILD_TOOL_OPTIONS defined.
# Changes current dir.
add_external_tool ()
{
  local GITHUB_NAME="$1"
  local EXE_NAME="$2"
  local OUTPUT_BIN="$3"
  shift 2

  TOOL_BRANCH_NAME='master'
  # Temporary, may be useful again in future: use castle-model-viewer from another branch, to compile with this CGE branch
  # if [ "${GITHUB_NAME}" = 'castle-model-viewer' ]; then
  #   TOOL_BRANCH_NAME='shapes-rendering-2'
  # fi

  local TEMP_PATH_TOOL="${TEMP_PARENT}tool-${GITHUB_NAME}/"
  mkdir -p "${TEMP_PATH_TOOL}"
  cd "${TEMP_PATH_TOOL}"
  download "https://codeload.github.com/castle-engine/${GITHUB_NAME}/zip/${TOOL_BRANCH_NAME}" "${GITHUB_NAME}".zip
  do_unzip "${GITHUB_NAME}".zip
  cd "${GITHUB_NAME}-${TOOL_BRANCH_NAME}"

  # special exceptional addition for pascal-language-server, that has jsonstream as a submodule
  if [[ "${GITHUB_NAME}" = 'pascal-language-server' ]]; then
    download https://codeload.github.com/Isopod/jsonstream/zip/master jsonstream.zip
    do_unzip jsonstream.zip
    rm -Rf server/deps/jsonstream # zip contains empty dir with it
    mv jsonstream-master server/deps/jsonstream
    lazbuild_twice "${CASTLE_LAZBUILD_OPTIONS[@]}" server/deps/jsonstream/pascal/package/jsonstreampkg.lpk
  fi

  if [[ "${OS}" = 'darwin' && "${GITHUB_NAME}" != 'pascal-language-server' ]]; then
    # on macOS, build app bundle, and move it to output path
    castle-engine "${CASTLE_BUILD_TOOL_OPTIONS[@]}" package --package-format=mac-app-bundle
    if [[ -n "${APPLE_BUNDLE_NOTARIZE:-}" ]]; then
      "${APPLE_BUNDLE_NOTARIZE}" \
        "${EXE_NAME}".app \
        "${EXE_NAME}"
    fi
    mv "${EXE_NAME}".app "${OUTPUT_BIN}"
  else
    castle-engine "${CASTLE_BUILD_TOOL_OPTIONS[@]}" compile
    sign_executables "${EXE_NAME}"
    mv "${EXE_NAME}" "${OUTPUT_BIN}"

    if [[ "${GITHUB_NAME}" = 'castle-model-viewer' ]]; then
      castle-engine "${CASTLE_BUILD_TOOL_OPTIONS[@]}" compile --manifest-name=CastleEngineManifest.converter.xml
      local BONUS_EXE_NAME
      BONUS_EXE_NAME="castle-model-converter${EXE_EXTENSION}"
      sign_executables "${BONUS_EXE_NAME}"
      mv "${BONUS_EXE_NAME}" "${OUTPUT_BIN}"
    fi
  fi
}

# Followup to "make clean" that cleans even more stuff,
# good to really have 100% clean state for packing.
# Deletes files in current working directory (and doesn't change current working directory).
#
# Note: It doesn't delete bin-to-keep, created and used in this script.
cge_clean_all ()
{
  # Delete
  # - backup files from
  #     Emacs (*~),
  #     Lazarus (backup),
  #     Delphi (*.~???),
  #     Blender (*.blend?),
  #     QtCreator (*.pro.user).
  # - macOS app bundles (made by "make examples-laz", not cleaned up by "make clean").
	"${FIND}" . \
    '(' -type d -name 'bin-to-keep' -prune ')' -or \
    '(' -type f '(' \
          -iname '*~' -or \
          -iname '*.bak' -or \
          -iname '*.~???' -or \
          -iname '*.pro.user' -or \
          -iname '*.blend?' \
        ')' -exec rm -f '{}' ';' ')' -or \
    '(' -type d '(' \
          -iname 'backup' -or \
          -iname '*.app' -or \
          -iname '*.dSYM' \
        ')' -exec rm -Rf '{}' ';' -prune ')'

  # Delete pasdoc generated documentation in doc/pasdoc/ and doc/reference/
	"${MAKE}" -C doc/pasdoc/ clean

  # Delete closed-source libs you may have left in tools/build-tool/data
  # (as some past instructions recommended to copy them into CGE tree).
	rm -Rf tools/build-tool/data/android/services/chartboost/app/libs/*.jar \
	       tools/build-tool/data/android/services/startapp/app/libs/*.jar \
	       tools/build-tool/data/ios/services/game_analytics/cge_project_name/game_analytics/GameAnalytics.h \
	       tools/build-tool/data/ios/services/game_analytics/cge_project_name/game_analytics/libGameAnalytics.a

  # Delete previous pack_release.sh outputs.
  #
  # They are written to the current directory, which can in principle be anything.
  # 2 typical cases are: CGE root or tools/internal/pack_release/
  # (when following the "./pack_release.sh ..."
  # example in the header of this script).
  # E.g. test-and-pack-runner-native.yml packs zip and then innosetup,7z
  # in the same CGE directory, the 2nd run should not include the zip.
  rm -f {,tools/internal/pack_release/}castle-engine*.{zip,7z,tar,tar.xz} \
        {,tools/internal/pack_release/}castle-engine-setup-*.exe

  # Delete bundled FPC leftovers
	rm -Rf fpc-*.zip tools/contrib/fpc/

  # Cleanup .exe more brutally.
  # TODO: This should not be needed "castle-engine clean" done by "make clean"
  # should clean all relevant exes, cross-platform.
  # This is just a temporary workaround of the fact that our Delphi projects right now
  # sometimes leave artifacts -- xxx_standalone.exe, base_tests/Win32/Debug/xxx.exe .
  "${FIND}" examples/ -iname '*.exe' -execdir rm -f '{}' ';'

  # Delete installed subdir (in case you did
  # "make install PREFIX=${CASTLE_ENGINE_PATH}/installed/", as some CI jobs do)
  rm -Rf installed/

  # Made by "make examples-laz", not cleaned up by "make clean".
  rm -f examples/audio/test_sound_source_allocator/mainf.lrs \
        examples/lazarus/model_3d_with_2d_controls/model_3d_with_2d_controls.obj

  # Sometimes made by "make prepare-examples", not cleaned up by "make clean"
  # (as may contain user data, API keys, that is also not auto-generated).
  rm -f examples/network/ask_openai_assistant/code/openai_config.inc \
        examples/network/random_image_from_unsplash/code/unsplash_secrets.inc
}

# Prepare directory with precompiled CGE.
#
# Reads $OS, $CPU (set by parse_parameters).
#
# Output:
#
# - $TEMP_PATH: absolute directory that contains various temp stuff.
#   Clean it afterwards.
#
# - $CASTLE_ENGINE_PATH: absolute path to dir with compiled engine,
#   always named 'castle_game_engine',
#   ready to be packed in to zip / installer etc.
#
#   Note that, depending on $CASTLE_PACK_GHA_DISK_SPACE_SAVE,
#   this is either:
#   - transformed original CASTLE_ENGINE_PATH
#     (when $CASTLE_PACK_GHA_DISK_SPACE_SAVE=true)
#   - or subdirectory of $TEMP_PATH, named castle_game_engine
#
#   (This CASTLE_ENGINE_PATH is guaranteed to end with path delimiter,
#   i.e. slash on Unix or backslash on Windows).
#
# - $ARCHIVE_NAME_BUNDLE: empty string or '-bundle',
#   depending on whether CGE_PACK_BUNDLE was defined.
pack_platform_dir ()
{
  # comparisons in this script assume lowercase OS name, like darwin or win32
  OS=$(echo -n "${OS}" | tr '[:upper:]' '[:lower:]')

  # restore CGE path, otherwise it points to a temporary (and no longer existing)
  # dir after one execution of do_pack_platform
  export CASTLE_ENGINE_PATH="${ORIGINAL_CASTLE_ENGINE_PATH}"
  if [[ ! -d "${CASTLE_ENGINE_PATH}" ]]; then
    echo "Error: CASTLE_ENGINE_PATH does not point to a valid directory: ${CASTLE_ENGINE_PATH}."
    exit 1
  fi

  case "${OS}" in
    win32|win64) local EXE_EXTENSION='.exe' ;;
    *)           local EXE_EXTENSION=''     ;;
  esac

  # Pass options to compile indicating target OS/CPU for everything
  export CASTLE_FPC_OPTIONS="-T${OS} -P${CPU}"
  # bash array of arguments to "castle-engine"
  export CASTLE_BUILD_TOOL_OPTIONS=(--os="${OS}" --cpu="${CPU}")
  # bash array of arguments to "lazbuild"
  local CASTLE_LAZBUILD_OPTIONS=(--os="${OS}" --cpu="${CPU}")
  # On Linux and FreeBSD, build editor (and LCL packages it uses) with GTK 2.
  # Lazarus main (since 2026) defaults to GTK 3, but we still use GTK 2
  # for the editor, because of known issues with GTK 3.
  case "${OS}" in
    linux|freebsd)
      CASTLE_LAZBUILD_OPTIONS=("${CASTLE_LAZBUILD_OPTIONS[@]}" --widgetset=gtk2)
      ;;
  esac
  # bash array of arguments to "make"
  local MAKE_OPTIONS=(BUILD_TOOL=castle-engine) # use build tool on $PATH

  if [[ "${VERBOSE}" != 'true' ]]; then
    CASTLE_FPC_OPTIONS="${CASTLE_FPC_OPTIONS} -vi-"
    CASTLE_BUILD_TOOL_OPTIONS=("${CASTLE_BUILD_TOOL_OPTIONS[@]}" --compiler-option=-vi-)
    CASTLE_LAZBUILD_OPTIONS=("${CASTLE_LAZBUILD_OPTIONS[@]}" -q)
    MAKE_OPTIONS=("${MAKE_OPTIONS[@]}" --quiet)
  fi

  # Create temporary CGE copy, for packing
  TEMP_PATH="${TEMP_PARENT}release/"
  if which cygpath.exe > /dev/null; then
    # must be native (i.e. cannot be Unix path on Cygwin) as this path
    # (or paths derived from it) is used by CGE native tools
    # e.g. for compiling fpc-cge.
    TEMP_PATH="$(cygpath --mixed "${TEMP_PATH}")"
  fi
  mkdir -p "$TEMP_PATH"
  local TEMP_PATH_CGE="${TEMP_PATH}castle_game_engine/"

  if [[ "${CASTLE_PACK_GHA_DISK_SPACE_SAVE:-}" = 'true' ]]; then
    # Instead of copying, which uses 2x disk space, just reuse existing dir.
    # This dir will be cleaned and transformed into release contents.
    # So the CASTLE_PACK_GHA_DISK_SPACE_SAVE is only good to make 1 release
    # (for 1 OS/CPU) after which the directory should be discarded,
    # which happens when we use GitHub Actions + GH-hosted runner
    # with just 1 platform per job.
    TEMP_PATH_CGE="${CASTLE_ENGINE_PATH}/"
  else
    cp -R "${CASTLE_ENGINE_PATH}" "${TEMP_PATH_CGE}"
  fi

  # Do some checks:
  # - TEMP_PATH_CGE, determined above,
  #   must end with / . It will be used for new CASTLE_ENGINE_PATH
  #   which we gaurantee ends with / .
  # - TEMP_PATH_CGE last subdir must be castle_game_engine .
  if [[ "$(basename "${TEMP_PATH_CGE}")" != 'castle_game_engine' ]]; then
    echo "Error: TEMP_PATH_CGE last subdir must be castle_game_engine. But TEMP_PATH_CGE is ${TEMP_PATH_CGE}"
    exit 1
  fi
  if [[ "${TEMP_PATH_CGE: -1}" != '/' ]]; then
    echo "Error: TEMP_PATH_CGE must end with /. But TEMP_PATH_CGE is ${TEMP_PATH_CGE}"
    exit 1
  fi
  # Archives are written directly to OUTPUT_DIRECTORY while packing
  # TEMP_PATH_CGE, so OUTPUT_DIRECTORY must not be inside it.
  case "$(cd "${OUTPUT_DIRECTORY}" && pwd -P)/" in
    "$(cd "${TEMP_PATH_CGE}" && pwd -P)/"*)
      echo "Error: Run pack_release.sh outside of ${TEMP_PATH_CGE} (e.g. from its parent), as archives are written to the current directory."
      exit 1 ;;
  esac

  cd "${TEMP_PATH_CGE}"

  # Initial cleanups after "cp -R ...".
  # .cache and .cge-jenkins-lazarus are created in Jenkins + Docker job, where $HOME is equal to CGE dir.
  rm -Rf .git .svn .cache .cge-jenkins-lazarus

  # Extend castleversion.inc with GIT hash
  # (useful to have exact version in case of snapshots).
  # $GIT_COMMIT is defined by Jenkins, see https://wiki.jenkins.io/display/JENKINS/Building+a+software+project#Buildingasoftwareproject-belowJenkinsSetEnvironmentVariables
  if [[ -n "${GIT_COMMIT:-}" ]]; then
    echo "+ ' (commit ${GIT_COMMIT})'" >> src/base/castleversion.inc
  fi

  # update environment to use CGE in temporary location
  export CASTLE_ENGINE_PATH="${TEMP_PATH_CGE}"

  lazbuild_twice "${CASTLE_LAZBUILD_OPTIONS[@]}" packages/lazarus/castle_engine_base.lpk
  lazbuild_twice "${CASTLE_LAZBUILD_OPTIONS[@]}" packages/lazarus/castle_engine_window.lpk
  lazbuild_twice "${CASTLE_LAZBUILD_OPTIONS[@]}" packages/lazarus/castle_engine_lcl.lpk
  lazbuild_twice "${CASTLE_LAZBUILD_OPTIONS[@]}" packages/lazarus/castle_engine_editor_components.lpk

  # Make sure no leftovers from previous compilations remain,
  # to not pack them in release.
  "${MAKE}" clean "${MAKE_OPTIONS[@]}"
  cge_clean_all

  # Compile tools (except editor) with just FPC
  "${MAKE}" tools "${MAKE_OPTIONS[@]}" BUILD_TOOL="castle-engine ${CASTLE_BUILD_TOOL_OPTIONS[*]}"

  # Compile fpc-cge internal tool
  castle-engine "${CASTLE_BUILD_TOOL_OPTIONS[@]}" --project "${TEMP_PATH_CGE}"tools/internal/fpc-cge/ compile

  # Place tools (except editor) binaries in bin-to-keep subdirectory
  mkdir -p "${TEMP_PATH_CGE}"bin-to-keep
  # bash array of tools to copy to bin-to-keep subdirectory
  TOOLS_EXES=(
    tools/build-tool/castle-engine"${EXE_EXTENSION}"
    tools/texture-font-to-pascal/texture-font-to-pascal"${EXE_EXTENSION}"
    tools/image-to-pascal/image-to-pascal"${EXE_EXTENSION}"
    tools/castle-curves/castle-curves"${EXE_EXTENSION}"
    tools/to-data-uri/to-data-uri"${EXE_EXTENSION}"
    tools/internal/fpc-cge/fpc-cge"${EXE_EXTENSION}"
  )
  # move to bin-to-keep
  mv "${TOOLS_EXES[@]}" "${TEMP_PATH_CGE}"bin-to-keep
  # codesign tools (castle-engine etc.) on macOS and Windows
  sign_executables "${TEMP_PATH_CGE}"bin-to-keep/*

  # Compile castle-editor with lazbuild (or CGE build tool, to get macOS app bundle),
  # place it in bin-to-keep subdirectory
  if [[ "${OS}" = 'darwin' ]]; then
    cd tools/castle-editor/
    castle-engine "${CASTLE_BUILD_TOOL_OPTIONS[@]}" package --package-format=mac-app-bundle
    cd ../../
    mv tools/castle-editor/castle-editor.app \
       "${TEMP_PATH_CGE}"bin-to-keep
    if [[ -n "${APPLE_BUNDLE_NOTARIZE:-}" ]]; then
      "${APPLE_BUNDLE_NOTARIZE}" \
        "${TEMP_PATH_CGE}"bin-to-keep/castle-editor.app \
        castle-editor
    fi
  else
    lazbuild_twice "${CASTLE_LAZBUILD_OPTIONS[@]}" tools/castle-editor/castle_editor.lpi
    EDITOR_EXE_NAME="tools/castle-editor/castle-editor${EXE_EXTENSION}"
    sign_executables "${EDITOR_EXE_NAME}"
    mv "${EDITOR_EXE_NAME}" "${TEMP_PATH_CGE}"bin-to-keep
  fi

  # On Linux compile also Qt5 editor version.
  #
  # But do not do this on Raspberry Pi (Arm), as it fails at linking
  # (too old libqt5-pas-dev on Raspbian, it seems)
  # with
  # /usr/bin/ld: /home/jenkins/.lazarus/lib/LazOpenGLContext/lib/arm-linux/qt5/qlclopenglwidget.o: in function `TQTOPENGLWIDGET__EVENTFILTER':
  # /usr/local/fpc_lazarus/fpc3.2.2-lazarus2.2.2/src/lazarus/2.2.2/components/opengl/qlclopenglwidget.pas:106: undefined reference to `QLCLOpenGLWidget_Create'
  # /usr/bin/ld: /usr/local/fpc_lazarus/fpc3.2.2-lazarus2.2.2/src/lazarus/2.2.2/components/opengl/qlclopenglwidget.pas:104: undefined reference to `QLCLOpenGLWidget_InheritedPaintGL'
  # /usr/bin/ld: /usr/local/fpc_lazarus/fpc3.2.2-lazarus2.2.2/src/lazarus/2.2.2/components/opengl/qlclopenglwidget.pas:105: undefined reference to `QLCLOpenGLWidget_override_paintGL'
  # /usr/bin/ld: /usr/local/fpc_lazarus/fpc3.2.2-lazarus2.2.2/src/lazarus/2.2.2/components/opengl/qlclopenglwidget.pas:106: undefined reference to `QLCLOpenGLWidget_override_paintGL'
  #
  # Same with Lazarus 3.0.0 on Raspberry Pi 64-bit,
  # /usr/bin/ld: /home/michalis/installed/fpc_lazarus/fpc3.2.3-lazarus3.0.0/src/lazarus/3.0.0/lcl/units/aarch64-linux/qt5/qtint.o: in function `CREATE':
  # /home/michalis/installed/fpc_lazarus/fpc3.2.3-lazarus3.0.0/src/lazarus/3.0.0/lcl/interfaces//qt5/qtobject.inc:44: undefined reference to `QGuiApplication_setFallbackSessionManagementEnabled'
  # /usr/bin/ld: /home/michalis/installed/fpc_lazarus/fpc3.2.3-lazarus3.0.0/src/lazarus/3.0.0/lcl/units/aarch64-linux/qt5/qtobjects.o: in function `ENDX11SELECTIONLOCK':
  # /home/michalis/installed/fpc_lazarus/fpc3.2.3-lazarus3.0.0/src/lazarus/3.0.0/lcl/interfaces//qt5/qtobjects.pas:3873: undefined reference to `QTimer_singleShot3'
  #
  # 2024-03-27: Disable building castle-editor-qt5, because Lazarus 3.2 is not compatible
  # with libqt5pas in Debian.
  # We could update libqt5pas using https://github.com/davidbannon/libqt5pas/releases ,
  # but this is pointless if it will fail for users anyway.
  # See also
  # https://github.com/gcarreno/setup-lazarus?tab=readme-ov-file
  # https://forum.lazarus.freepascal.org/index.php/topic,65619.msg500216.html#msg500216
  #
  # if [[ "${OS}" = 'linux' && "${CPU}" != 'arm' && "${CPU}" != 'aarch64' ]]; then
  #   lazbuild_twice "${CASTLE_LAZBUILD_OPTIONS[@]}" tools/castle-editor/castle_editor.lpi --widgetset=qt5
  #   cp tools/castle-editor/castle-editor"${EXE_EXTENSION}" \
  #      "${TEMP_PATH_CGE}"bin-to-keep/castle-editor-qt5
  # fi

  # Add DLLs on Windows
  case "${OS}" in
    win32|win64)
      cp "${CASTLE_ENGINE_PATH}"/tools/build-tool/data/external_libraries/"${CPU}"-"${OS}"/*.dll \
         "${CASTLE_ENGINE_PATH}"/tools/build-tool/data/external_libraries/"${CPU}"-"${OS}"/openssl/*.dll \
         "${TEMP_PATH_CGE}"bin-to-keep
      ;;
  esac

  # Make sure no leftovers from tools compilation remain
  "${MAKE}" clean "${MAKE_OPTIONS[@]}"
  cge_clean_all

  # After make clean, make sure bin/ exists and is filled with what we need
  mv "${TEMP_PATH_CGE}"bin-to-keep "${TEMP_PATH_CGE}"bin

  if [[ "${OS}" = 'darwin' ]]; then
    if [[ ! -d "${TEMP_PATH_CGE}"bin/castle-editor.app ]]; then
      echo "Error: castle-editor.app not found in bin/ at packaging macOS release"
      exit 1
    fi
  fi

  # Add PasDoc docs
  "${MAKE}" -C doc/pasdoc/ clean html "${MAKE_OPTIONS[@]}"
  # Remove pasdoc leftovers,
  # including pasdoc dir and zip/tar.gz left after tasks like '(Windows) Get PasDoc' and '(macOS) Get PasDoc'.
  # Otherwise they'd get packaged.
  rm -Rf doc/pasdoc/cache/ pasdoc/ pasdoc-*.zip pasdoc-*.tar.gz

  # Add tools
  add_external_tool castle-model-viewer castle-model-viewer"${EXE_EXTENSION}" "${TEMP_PATH_CGE}"bin
  add_external_tool castle-image-viewer castle-image-viewer"${EXE_EXTENSION}" "${TEMP_PATH_CGE}"bin
  add_external_tool pascal-language-server server/pasls"${EXE_EXTENSION}" "${TEMP_PATH_CGE}"bin

  # Add bundled tools (FPC)
  ARCHIVE_NAME_BUNDLE=''
  case "${CGE_PACK_BUNDLE:-}" in
    'yes')
      cd "${TEMP_PATH_CGE}"tools/contrib/
      # gh release download --repo castle-engine/castle-fpc --pattern "fpc-${OS}-${CPU}.zip"
      # Better than "gh", use wget / curl (in "download" bash function) as it doesn't require GH_TOKEN.
      download https://github.com/castle-engine/castle-fpc/releases/download/snapshot/fpc-"${OS}"-"${CPU}".zip \
        fpc-dist.zip
      do_unzip fpc-dist.zip
      rm -f fpc-dist.zip # remove as soon as no longer needed, to save disk space, important for GHA on GH-hosted runners
      ARCHIVE_NAME_BUNDLE='-bundle'

      # fpc binaries are now in "${TEMP_PATH_CGE}"tools/contrib/fpc/bin.
      # Note that we don't codesign them, because castle-fpc CI already
      # signed them (for macOS and Windows).
      # See https://github.com/castle-engine/castle-fpc workflows.

      mv "${TEMP_PATH_CGE}"bin/fpc-cge"${EXE_EXTENSION}" "${TEMP_PATH_CGE}"tools/contrib/fpc/bin
      ;;
    'no'|'')
      # remove useless fpc-cge in this case
      rm -f "${TEMP_PATH_CGE}"tools/contrib/fpc/bin/fpc-cge"${EXE_EXTENSION}"
      ;;
    *)
      # Clearly fail when CGE_PACK_BUNDLE is invalid, to avoid situation
      # that bundle releases are silently not updated, see
      # https://forum.castle-engine.io/t/cant-unpack-latest-release-of-cge/2052/2
      echo "Unknown CGE_PACK_BUNDLE value: ${CGE_PACK_BUNDLE}"
      exit 1
      ;;
  esac
}

# Prepare Windows installer using InnoSetup with precompiled CGE.
# Requires InnoSetup installed.
# Result is placed in OUTPUT_DIRECTORY.
pack_innosetup ()
{
  local ARCHIVE_NAME="castle-engine-setup-${CGE_VERSION}"

  # Detect iscc location
  INNO_SETUP_CLI='iscc'
  if ! which "${INNO_SETUP_CLI}" > /dev/null; then
    # if not on $PATH, try default location
    INNO_SETUP_CLI='c:/Program Files (x86)/Inno Setup 6/iscc.exe'
  fi

  # Remove trailing slash from CASTLE_ENGINE_PATH, to be safe it's good for
  # MyAppSrcDir. This is just paranoid, possibly original CASTLE_ENGINE_PATH
  # would be handled OK as well.
  CASTLE_ENGINE_PATH_STRIP_FINAL_SLASH="${CASTLE_ENGINE_PATH%/}"

  local ISS_FILE
  ISS_FILE="${CASTLE_ENGINE_PATH}/tools/internal/pack_release/cge-windows-setup.iss"

  # bash array with InnoSetup options.
  # See https://jrsoftware.org/ishelp/index.php?topic=compilercmdline
  # and https://jrsoftware.org/ispphelp/index.php?topic=isppcc (for preprocessor additional options).
  local INNO_SETUP_OPTIONS
  INNO_SETUP_OPTIONS=(
    "${ISS_FILE}"
    "/O${OUTPUT_DIRECTORY}"
    "/F${ARCHIVE_NAME}"
    "/DMyAppSrcDir=${CASTLE_ENGINE_PATH_STRIP_FINAL_SLASH}"
    "/DMyAppVersion=${CGE_VERSION}"
  )

  # Extend INNO_SETUP_OPTIONS for signing
  if [[ -n "${SIGN_EXECUTABLES:-}" ]]; then
    # Reading InnoSetup docs, they want indirection which makes this complicated.
    # Command-line option "/Sname=command" must be used to define a sign tool.
    # Then in the .iss script, "SignTool=name $f" must be used to actually sign
    # (we enable this when CastleSigning is defined).
    INNO_SETUP_OPTIONS+=(
      "/SCastleSignTool=bash ${SIGN_EXECUTABLES} \$p"
      "/DCastleSigning"
    )
  fi

  "${INNO_SETUP_CLI}" "${INNO_SETUP_OPTIONS[@]}"

  # No longer necessary: InnoSetup now signs the installer and uninstaller
  # automatically.
  #sign_executables "${OUTPUT_DIRECTORY}/${ARCHIVE_NAME}.exe"
}

# Start packing to archive.
# Pass $ARCHIVE_NAME as $1.
# After this, the current working directory contains a child called
# castle_game_engine/ which you should pack to "${OUTPUT_DIRECTORY}/${ARCHIVE_NAME}".
common_pack_begin ()
{
  local ARCHIVE_NAME
  ARCHIVE_NAME="$1"
  shift 1

  cd "${CASTLE_ENGINE_PATH}"/..

  # Remove old archive, as both zip and 7z would just add to existing archive
  # if it exists, while we want to create new one.
  rm -f "${OUTPUT_DIRECTORY}/${ARCHIVE_NAME}"
}

# Prepare zip with precompiled CGE.
# zip is placed in OUTPUT_DIRECTORY.
pack_zip ()
{
  local ARCHIVE_NAME="castle-engine-${CGE_VERSION}-${OS}-${CPU}${ARCHIVE_NAME_BUNDLE}.zip"
  common_pack_begin "${ARCHIVE_NAME}"
  zip -r "${OUTPUT_DIRECTORY}/${ARCHIVE_NAME}" castle_game_engine/
}

# Pack to 7z.
# This has significantly smaller file size than zip.
# On Windows 11, 7z is supported natively (double-click opens it in Explorer).
pack_7z ()
{
  local ARCHIVE_NAME="castle-engine-${CGE_VERSION}-${OS}-${CPU}${ARCHIVE_NAME_BUNDLE}.7z"
  common_pack_begin "${ARCHIVE_NAME}"
  7z a -t7z -mx=9 "${OUTPUT_DIRECTORY}/${ARCHIVE_NAME}" castle_game_engine
}

# Pack to tar.xz.
# This has significantly smaller file size than zip.
# Popular on Linux, e.g. https://www.blender.org/download/ uses tar.xz.
pack_tarxz ()
{
  local ARCHIVE_NAME="castle-engine-${CGE_VERSION}-${OS}-${CPU}${ARCHIVE_NAME_BUNDLE}.tar.xz"
  common_pack_begin "${ARCHIVE_NAME}"
  # xz options: -T0 uses all cores (big speedup on multi-core machines),
  # -9 is max compression level.
  # --block-size=48MiB: in multi-threaded mode, xz splits input into blocks
  # compressed in parallel. The default block size for -9 is 192 MiB,
  # which gives too few blocks to keep all cores busy (release tar is ~1-3 GB).
  # Smaller blocks make compression faster on multi-core machines,
  # with archive larger by <1%. Multi-block archives can also be decompressed
  # in parallel by xz >= 5.4.
  tar -cf - castle_game_engine/ | xz -T0 -9 --block-size=48MiB > "${OUTPUT_DIRECTORY}/${ARCHIVE_NAME}"
}

# Pack to uncompressed tar.
# Caller can compress it later, e.g. by "xz -T0 -9 --block-size=48MiB castle-engine-....tar"
# (same options as pack_tarxz) to get the same tar.xz as pack_tarxz.
pack_tar ()
{
  local ARCHIVE_NAME="castle-engine-${CGE_VERSION}-${OS}-${CPU}${ARCHIVE_NAME_BUNDLE}.tar"
  common_pack_begin "${ARCHIVE_NAME}"
  tar -cf - castle_game_engine/ > "${OUTPUT_DIRECTORY}/${ARCHIVE_NAME}"
}

# ----------------------------------------------------------------------------
# Main body

parse_parameters "$@"
detect_platform
check_fpc_version
check_lazarus_version
prepare_build_tool
calculate_cge_version
pack_platform_dir
for ONE_PACK_FORMAT in ${PACK_FORMAT//,/ }; do
  "pack_${ONE_PACK_FORMAT}"
done
