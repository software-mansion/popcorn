#!/bin/bash
# Build OTP/BEAM for WebAssembly (wasm32-emscripten).
#
# Usage:
#   scripts/build-beam.sh [OPTIONS] <build-mode>
#
# Build modes (positional):
#   debug       Debug build
#   release     Release build
#
# Options:
#   --with-crypto         Include static OpenSSL + crypto/asn1 NIFs
#   --otp-tag <TAG>       OTP git tag to clone (default: OTP-29.0.6)
#   --source <path>       Use local OTP source instead of cloning
#   --outdir <dir>        Output directory (default: popcorn/out)
#   --clean               Clean before building (removes popcorn/sources/otp)
#   -j <N>                Parallel jobs
#   -v, --verbose         Show output of underlying build commands
#   -h, --help            Show this help
set -euo pipefail

LOG_PREFIX="BUILD BEAM"
# shellcheck source=_common.sh
source "$(dirname "${BASH_SOURCE[0]}")/_common.sh"

DEFAULT_OTP_TAG="OTP-29.0.6"
SOURCES_DIR="${PROJECT_ROOT}/popcorn/sources"
VERBOSE=false

# Run a command, hiding its output unless --verbose is set. On failure the
# captured output is replayed so errors are never swallowed.
run() {
    if [[ "${VERBOSE}" == "true" ]]; then
        "$@"
        return
    fi
    local logfile
    logfile=$(mktemp)
    if ! "$@" > "${logfile}" 2>&1; then
        cat "${logfile}" >&2
        rm -f "${logfile}"
        return 1
    fi
    rm -f "${logfile}"
}

usage() {
    cat << EOF
Usage: $0 [OPTIONS] <build-mode>

Build OTP/BEAM for WebAssembly (wasm32-emscripten).

Build modes (positional):
  debug       Debug build
  release     Release build

Options:
  --with-crypto         Include static OpenSSL + crypto/asn1 NIFs
  --otp-tag <TAG>       OTP git tag to clone (default: ${DEFAULT_OTP_TAG})
  --source <path>       Use local OTP source instead of cloning
  --outdir <dir>        Output directory (default: popcorn/out)
  --clean               Clean before building (removes popcorn/sources/otp)
  -j <N>                Parallel jobs
  -v, --verbose         Show output of underlying build commands
  -h, --help            Show this help

Source selection (from higher to lower priority):
  1. --source flag if provided
  2. \$OTP_SOURCE environment variable (or from .env in project root)
  3. Default: clone OTP tag ${DEFAULT_OTP_TAG}

Examples:
  $0 debug
  $0 --with-crypto release
  $0 --source /local/otp --otp-tag OTP-29.0.6 debug
EOF
    exit 0
}

ensure_emscripten() {
    if ! command -v emconfigure &> /dev/null; then
        error "emscripten is required but not found. Please install emscripten."
    fi
}

default_jobs() {
    nproc 2>/dev/null || sysctl -n hw.ncpu 2>/dev/null || echo 4
}


clone_otp() {
    local tag="$1"
    local original_dir="${SOURCES_DIR}/otp-original"

    if [[ -d "${original_dir}" ]]; then
        if ! git -C "${original_dir}" rev-parse --verify --quiet "refs/tags/${tag}^{commit}" > /dev/null; then
            log "Fetching OTP ${tag}..."
            run git -C "${original_dir}" fetch --depth 1 origin "refs/tags/${tag}:refs/tags/${tag}"
        fi

        if [[ "$(git -C "${original_dir}" rev-parse HEAD)" != "$(git -C "${original_dir}" rev-parse "refs/tags/${tag}^{commit}")" ]]; then
            log "Checking out OTP ${tag}..."
            run git -C "${original_dir}" checkout --quiet --detach "${tag}"
        fi

        log "OTP source already cloned at ${original_dir}"
        return
    fi

    log "Cloning OTP ${tag}..."
    mkdir -p "${SOURCES_DIR}"
    run git clone --depth 1 --branch "${tag}" \
        https://github.com/erlang/otp.git "${original_dir}"
    success "OTP ${tag} cloned."
}

setup_otp_source() {
    local source="$1"
    local tag="$2"
    local original_dir="${SOURCES_DIR}/otp-original"

    if [[ -n "${source}" ]]; then
        # Resolve relative paths against PROJECT_ROOT
        local resolved="${source}"
        if [[ "${resolved}" != /* ]]; then
            resolved="${PROJECT_ROOT}/${resolved}"
        fi

        if [[ ! -d "${resolved}" ]]; then
            error "Local OTP source '${source}' does not exist (resolved to: ${resolved})"
        fi

        # Use local source as otp-original (symlink or copy)
        if [[ ! -d "${original_dir}" ]]; then
            log "Copying local OTP source to otp-original..."
            cp -a "${resolved}" "${original_dir}"
        fi
    else
        clone_otp "${tag}"
    fi
}


patch_otp() {
    log "Patching OTP sources..."
    run "${PROJECT_ROOT}/scripts/patch-beam.sh"
}


run_autoconf() {
    local beam_dir="$1"
    local stamp="${beam_dir}/.stamp-autoconf"
    local hash_paths=(
        "${beam_dir}/erts/configure.ac"
        "${beam_dir}/make/autoconf"
        "${beam_dir}/erts/configure"
    )

    local current_hash
    current_hash=$(hash_inputs "${hash_paths[@]}")

    if [[ -f "${stamp}" ]] && [[ "$(cat "${stamp}")" == "${current_hash}" ]]; then
        log "Autoconf up to date, skipping."
        return
    fi

    if ! git -C "${beam_dir}" diff --quiet || ! git -C "${beam_dir}" diff --cached --quiet; then
        error "OTP has uncommitted source changes before autoconf regeneration."
    fi

    log "Regenerating autoconf scripts..."
    (cd "${beam_dir}" && run ./otp_build update_configure --no-commit)

    if ! git -C "${beam_dir}" diff --quiet; then
        git -C "${beam_dir}" add -u
        git -C "${beam_dir}" "${GIT_COMMIT_CONFIG[@]}" \
            commit --quiet -m "Update configure scripts" \
            -m "Popcorn-Build-Artifact: configure"
    fi

    hash_inputs "${hash_paths[@]}" > "${stamp}"
    success "Autoconf done."
}


build_bootstrap() {
    local beam_dir="$1"
    local jobs="$2"

    if [[ -f "${beam_dir}/bootstrap/bin/erlc" ]]; then
        log "Native bootstrap exists, skipping."
        return
    fi

    log "Building native bootstrap..."
    (cd "${beam_dir}" && run ./configure --enable-bootstrap-only)
    (cd "${beam_dir}" && run make -j"${jobs}")
    success "Bootstrap complete."
}


compile_preloaded_modules() {
    local beam_dir="$1"
    local force="${2:-false}"
    local compile_prim_inet="${3:-false}"
    local ebin="${beam_dir}/erts/preloaded/ebin"
    local erlc="${beam_dir}/bootstrap/bin/erlc"
    local modules=(wasm erl_init)

    if [[ "${compile_prim_inet}" == "true" ]]; then
        modules+=(prim_inet)
    fi

    if [[ ! -x "${erlc}" ]]; then
        erlc="$(command -v erlc || true)"
        if [[ -z "${erlc}" ]]; then
            error "No erlc found. Install Erlang or build bootstrap before compiling preloaded modules."
        fi
    fi

    mkdir -p "${ebin}"
    for module in "${modules[@]}"; do
        local src="${beam_dir}/erts/preloaded/src/${module}.erl"
        local beam="${ebin}/${module}.beam"

        if [[ ! -f "${src}" ]]; then
            error "Preloaded source not found at ${src} (patch not applied?)"
        fi

        # Idempotent: skip if the beam is already newer than its source.
        if [[ "${force}" != "true" ]] && [[ -f "${beam}" ]] && [[ "${beam}" -nt "${src}" ]]; then
            log "Preloaded ${module}.beam up to date, skipping."
            continue
        fi

        log "Compiling preloaded ${module}.beam with ${erlc}..."
        # +deterministic matches how the committed preloaded beams are produced.
        run "${erlc}" +deterministic \
            -I "${beam_dir}/lib/kernel/src" \
            -I "${beam_dir}/lib/kernel/include" \
            -o "${ebin}" "${src}"
    done
    success "Preloaded modules compiled."
}


commit_preloaded_modules() {
    local beam_dir="$1"
    local ebin="erts/preloaded/ebin"
    local modules=(wasm erl_init prim_inet)
    local files=()
    local module

    for module in "${modules[@]}"; do
        [[ -f "${beam_dir}/${ebin}/${module}.beam" ]] && files+=("${ebin}/${module}.beam")
    done
    git -C "${beam_dir}" add "${files[@]}"
    if git -C "${beam_dir}" diff --cached --quiet; then
        return
    fi
    git -C "${beam_dir}" "${GIT_COMMIT_CONFIG[@]}" \
        commit --quiet -m "Update preloaded modules" \
        -m "Popcorn-Build-Artifact: preloaded"
}


# Prints the OpenSSL install prefix path.
build_openssl() {
    local mode="$1"
    local jobs="$2"

    log "Building OpenSSL for Wasm..."
    local openssl_args=("${mode}")
    if [[ -n "${jobs}" ]]; then
        openssl_args+=("-j" "${jobs}")
    fi

    # build-openssl.sh returns the prefix on stdout; its build chatter goes to
    # stderr, so quiet that (replaying on failure) rather than routing via run.
    local prefix
    if [[ "${VERBOSE}" == "true" ]]; then
        prefix=$("${PROJECT_ROOT}/scripts/build-openssl.sh" "${openssl_args[@]}")
    else
        local logfile
        logfile=$(mktemp)
        if ! prefix=$("${PROJECT_ROOT}/scripts/build-openssl.sh" "${openssl_args[@]}" 2>"${logfile}"); then
            cat "${logfile}" >&2
            rm -f "${logfile}"
            return 1
        fi
        rm -f "${logfile}"
    fi
    echo "${prefix}"
}


run_configure() {
    local beam_dir="$1"
    local mode="$2"
    local with_crypto="$3"
    local openssl_prefix="$4"
    local stamp="${beam_dir}/.stamp-configure"

    local current_hash
    current_hash=$(hash_inputs \
        "${beam_dir}/erts/configure" \
        "${BASH_SOURCE[0]}")
    # Include mode and crypto config in the hash
    current_hash="${current_hash}-${mode}-${with_crypto}-${openssl_prefix}"

    if [[ -f "${stamp}" ]] && [[ "$(cat "${stamp}")" == "${current_hash}" ]]; then
        log "Configure up to date, skipping."
        return
    fi

    log "Configuring for Emscripten (${mode})..."

    # Compiler flags
    if [[ "${mode}" == "debug" ]]; then
        export CFLAGS="-O0 -g -pthread"
    else
        export CFLAGS="-Os -flto -pthread"
    fi

    # Linker flags. The -s emcc settings belong to the emulator link only, see
    # emulator_link_settings.
    export LDFLAGS="-pthread -flto"

    # Autoconf cache variables for cross-compilation
    export ac_cv_func_pthread_create=yes
    export ac_cv_header_pthread_h=yes
    export ac_cv_sizeof_short=2
    export ac_cv_sizeof_int=4
    export ac_cv_sizeof_long=4
    export ac_cv_sizeof_long_long=8
    export ac_cv_sizeof_void_p=4
    export ac_cv_c_bigendian=no

    local build_guess
    build_guess=$("${beam_dir}/make/autoconf/config.guess")

    # Build configure arguments
    local configure_args=(
        --host=wasm32-unknown-emscripten
        --build="${build_guess}"
        --prefix=/otp
        --disable-jit
        --disable-sctp
        --disable-kernel-poll
        --disable-security-hardening-flags
        --without-common_test
        --without-diameter
        --without-edoc
        --without-eldap
        --without-eunit
        --without-ftp
        --without-jinterface
        --without-reltool
        --without-snmp
        --without-tftp
        --without-tools
        --without-termcap
        --without-wx
        --without-debugger
        --without-dialyzer
        --without-et
        --without-megaco
        --without-observer
        --without-odbc
        --without-os_mon
        --without-parsetools
        --without-ssh
        --without-mnesia
        --without-xmerl
        --without-runtime_tools
        --without-dynamic-trace
        --disable-vm-probes
        --without-threadnames
        --enable-builtin-zlib
        --disable-esock
        --disable-largefile
        --without-javac
    )

    # Crypto-specific flags
    if [[ "${with_crypto}" == "true" ]] && [[ -n "${openssl_prefix}" ]]; then
        configure_args+=(
            --with-ssl="${openssl_prefix}"
            --disable-dynamic-ssl-lib
            --enable-static-nifs=yes
        )

        (cd "${beam_dir}" && \
            export erl_xcomp_sysroot="${openssl_prefix}" \
                erl_xcomp_isysroot="${openssl_prefix}" \
                LIBS="-L${openssl_prefix}/lib -lcrypto -ldl -lm" && \
            run emconfigure ./configure \
            "${configure_args[@]}")
    else
        configure_args+=(
            --without-crypto
            --without-asn1
            --without-ssl
        )

        (cd "${beam_dir}" && run emconfigure ./configure \
            "${configure_args[@]}")
    fi

    echo "${current_hash}" > "${stamp}"
    success "Configure complete."
}


# emcc settings that shape the final emulator module. They must stay out of
# LDFLAGS: configure derives DED_LDFLAGS from it and links -shared conftests,
# where emcc >= 6 rejects EXPORTED_FUNCTIONS entries as undefined symbols.
emulator_link_settings() {
    local mode="$1"
    local flags="-sUSE_PTHREADS=1"
    # PTHREAD_POOL_SIZE accepts a JS expression (string)
    # which is then evaluated at runtime
    # It must be ['pthreadPoolSize'] rather than .pthreadPoolSize
    # as the Closure compiler would otherwise shorten it and it would
    # silently return undefined
    flags+=" -sPTHREAD_POOL_SIZE=\"Module['pthreadPoolSize']\""
    flags+=" -sPROXY_TO_PTHREAD=1"
    flags+=" -sENVIRONMENT=worker"
    flags+=" -sEXPORT_ES6=1"
    flags+=" -sINITIAL_MEMORY=64MB"
    flags+=" -sMAXIMUM_MEMORY=2GB"
    flags+=" -sALLOW_MEMORY_GROWTH=1"
    flags+=" -sINCOMING_MODULE_JS_API=arguments,wasmMemory,preRun,print,printErr,onExit,onAbort,locateFile,instantiateWasm"
    flags+=" -sEXPORTED_RUNTIME_METHODS=ENV,ccall,stringToNewUTF8,lengthBytesUTF8,FS_mkdirTree,FS_createDataFile"
    flags+=" -sEXPORTED_FUNCTIONS=['_main','_malloc','_free']"
    flags+=" -sFORCE_FILESYSTEM=1"
    flags+=" -sEXIT_RUNTIME=1"
    flags+=" -sMALLOC=emmalloc"
    if [[ "${mode}" == "debug" ]]; then
        flags+=" -sASSERTIONS=2"
    else
        flags+=" -sASSERTIONS=0"
    fi
    echo "${flags}"
}


build_beam() {
    local beam_dir="$1"
    local mode="$2"
    local jobs="$3"

    log "Building BEAM for Wasm (${mode}, ${jobs} jobs)..."

    local extra_emcc_link_flags
    extra_emcc_link_flags=$(emulator_link_settings "${mode}")
    local clock_library="${PROJECT_ROOT}/popcorn/emscripten/monotonic-clock.js"
    local mailbox_library="${PROJECT_ROOT}/popcorn/emscripten/mailbox.js"
    extra_emcc_link_flags+=" --js-library ${clock_library} --js-library ${mailbox_library}"
    # Set up JS bridge link flags if the bridge exists in the patched source
    local js_bridge_dir="${beam_dir}/erts/emulator/js_bridge"
    if [[ -d "${js_bridge_dir}" ]]; then
        extra_emcc_link_flags+=" --pre-js ${js_bridge_dir}/beam-bridge.pre.js --js-library ${js_bridge_dir}/js_bridge.js"
    fi
    if [[ "${mode}" == "release" ]]; then
        # -Oz runs binaryen's size passes; --closure additionally minifies the
        # JS glue. Closure renames unexported runtime internals, so external
        # code must only touch exported runtime methods and quoted Module
        # properties; TTY interception lives in beam-bridge.pre.js for this
        # reason.
        extra_emcc_link_flags+=" -Oz --closure 1"
    fi
    export EXTRA_EMCC_LINK_FLAGS="${extra_emcc_link_flags}"

    # OTP links the emulator with -export-dynamic, so that dynamically loaded
    # NIFs and drivers find its symbols. The Wasm runtime links them statically,
    # and exporting every symbol keeps unused code in it and bloats the JS glue.
    local make_settings="DEXPORT="

    # OTP's makefiles track neither external JS libraries nor link settings.
    local wasm_bin_dir="${beam_dir}/bin/wasm32-unknown-emscripten"
    local link_stamp="${wasm_bin_dir}/.stamp-link"
    local link_settings="${extra_emcc_link_flags} ${make_settings}"
    if [[ "${clock_library}" -nt "${wasm_bin_dir}/beam.emu" ]] ||
        [[ "${mailbox_library}" -nt "${wasm_bin_dir}/beam.emu" ]] ||
        [[ "$(cat "${link_stamp}" 2>/dev/null)" != "${link_settings}" ]]; then
        rm -f "${wasm_bin_dir}/beam.emu" "${wasm_bin_dir}/beam.smp"
    fi

    # erts/lib_src target dir is created on first build only
    if [[ ! -d "${beam_dir}/erts/lib_src/wasm32-unknown-emscripten" ]]; then
        (cd "${beam_dir}" && export ERL_TOP="${beam_dir}" && run emmake make -C erts/lib_src TARGET=wasm32-unknown-emscripten)
    fi

    (cd "${beam_dir}" && run emmake make TARGET=wasm32-unknown-emscripten "${make_settings}" -j"${jobs}")
    echo "${link_settings}" > "${link_stamp}"

    success "BEAM build complete."
}


copy_artifacts() {
    local beam_dir="$1"
    local outdir="$2"
    local variant=core
    if [[ "$3" == "true" ]]; then
        variant=crypto
    fi

    mkdir -p "${outdir}" "${outdir}/bin"

    local wasm_bin_dir="${beam_dir}/bin/wasm32-unknown-emscripten"

    cp "${wasm_bin_dir}/beam.wasm" "${outdir}/"
    local wasm_size
    wasm_size=$(du -h "${outdir}/beam.wasm" | cut -f1)
    log "beam.wasm: ${wasm_size}"

    sed 's/"beam\.emu"/"beam.emu.mjs"/g' \
        "${wasm_bin_dir}/beam.emu" > "${outdir}/beam.emu.mjs"
    echo 'export const wasmUrl = new URL("beam.wasm", import.meta.url).href;' >> "${outdir}/beam.emu.mjs"

    local runtime_dir="${outdir}/runtimes/${variant}"
    mkdir -p "${runtime_dir}"
    cp "${outdir}/beam.wasm" "${outdir}/beam.emu.mjs" \
        "${outdir}/otp/manifest.json" "${runtime_dir}/"

    for boot in start.boot start_clean.boot no_dot_erlang.boot vm.boot; do
        rm -f "${outdir}/bin/${boot}"
    done

    if [[ -f "${beam_dir}/bootstrap/bin/no_dot_erlang.boot" ]]; then
        cp "${beam_dir}/bootstrap/bin/no_dot_erlang.boot" "${outdir}/bin/vm.boot"
    fi

    success "Artifacts written to: ${outdir}"
}

main() {
    load_env

    local source="${OTP_SOURCE:-}"
    local otp_tag="${DEFAULT_OTP_TAG}"
    local outdir=""
    local with_crypto=false
    local clean=false
    local jobs=""
    local mode=""

    while [[ $# -gt 0 ]]; do
        case "$1" in
            -h|--help)
                usage
                ;;
            --with-crypto)
                with_crypto=true
                shift
                ;;
            --otp-tag)
                otp_tag="$2"
                shift 2
                ;;
            --source)
                source="$2"
                shift 2
                ;;
            --outdir)
                outdir="$2"
                shift 2
                ;;
            --clean)
                clean=true
                shift
                ;;
            -j)
                jobs="$2"
                shift 2
                ;;
            -v|--verbose)
                VERBOSE=true
                shift
                ;;
            debug|release)
                mode="$1"
                shift
                ;;
            *)
                error "Unknown option: $1"
                ;;
        esac
    done

    if [[ -z "${mode}" ]]; then
        error "Build mode is required. Use: debug, release"
    fi

    # Use single-threaded build in CI to avoid OOM (unless explicitly set)
    if [[ -n "${CI:-}" ]] && [[ -z "${jobs}" ]]; then
        jobs="1"
        log "CI detected, using -j 1 to avoid OOM"
    fi

    # Default jobs if not set
    if [[ -z "${jobs}" ]]; then
        jobs=$(default_jobs)
    fi

    local final_outdir="${outdir:-${PROJECT_ROOT}/popcorn/out}"
    local beam_dir="${SOURCES_DIR}/otp"

    ensure_emscripten

    # Clean if requested
    if [[ "${clean}" == "true" ]] && [[ -d "${beam_dir}" ]]; then
        log "Cleaning popcorn/sources/otp..."
        rm -rf "${beam_dir}"
    fi

    setup_otp_source "${source}" "${otp_tag}"

    patch_otp

    run_autoconf "${beam_dir}"

    # The native bootstrap emulator embeds erts/preloaded/ebin/*.beam while
    # building preload.c, before bootstrap/bin/erlc has been created.
    compile_preloaded_modules "${beam_dir}" true true

    build_bootstrap "${beam_dir}" "${jobs}"

    compile_preloaded_modules "${beam_dir}" true true
    commit_preloaded_modules "${beam_dir}"

    local openssl_prefix=""
    if [[ "${with_crypto}" == "true" ]]; then
        openssl_prefix=$(build_openssl "${mode}" "${jobs}")
    fi

    run_configure "${beam_dir}" "${mode}" "${with_crypto}" "${openssl_prefix}"

    build_beam "${beam_dir}" "${mode}" "${jobs}"

    run "${PROJECT_ROOT}/scripts/runtime-manifest.sh" \
        --beam-dir "${beam_dir}" \
        --outdir "${final_outdir}/otp" \
        --with-crypto "${with_crypto}"

    # The packager compiles these OTP applications instead of taking the host's
    run escript "${PROJECT_ROOT}/scripts/export-otp-apps.escript" \
        "${beam_dir}" "${final_outdir}/otp-apps"

    copy_artifacts "${beam_dir}" "${final_outdir}" "${with_crypto}"

    success "Build completed successfully!"
}

main "$@"
