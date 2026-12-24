#!/usr/bin/env bash
set -euo pipefail

# Downloads, SHA-256 verifies, and unpacks Amazon Corretto JDKs for cross-platform JLink assembly.
#
# Usage:
#   scripts/fetch-target-jdks.sh [--cache-dir <dir>] [--offline] --dest-dir <dir> <spec> [<spec> ...]
#
# Each <spec> is either:
#   <platform>=<jdk-major>          (exposes JDK home at <dest-dir>/<platform>)
#   <alias>:<platform>=<jdk-major>  (exposes JDK home at <dest-dir>/<alias>)
#
# Supported <platform> values:
#   linux-x86_64, linux-aarch_64, osx-aarch_64, osx-x86_64, windows-x86_64, host
# ("host" resolves automatically to the current machine's OS/arch.)

usage() {
  sed -n '4,14p' "$0" >&2
  exit 2
}

detect_host_platform() {
  local os arch
  os="$(uname -s)"
  arch="$(uname -m)"

  case "$os" in
    Linux)  os="linux" ;;
    Darwin) os="osx" ;;
    *)
      echo "Unsupported host OS for automatic detection: $os" >&2
      exit 1
      ;;
  esac

  case "$arch" in
    x86_64|amd64)  arch="x86_64" ;;
    arm64|aarch64) arch="aarch_64" ;;
    *)
      echo "Unsupported host architecture for automatic detection: $arch" >&2
      exit 1
      ;;
  esac

  printf '%s-%s\n' "$os" "$arch"
}

compute_sha256() {
  local file="$1"
  if command -v sha256sum >/dev/null 2>&1; then
    sha256sum "$file" | awk '{print $1}'
  elif command -v shasum >/dev/null 2>&1; then
    shasum -a 256 "$file" | awk '{print $1}'
  else
    echo "Neither sha256sum nor shasum is available to verify downloads." >&2
    exit 1
  fi
}

corretto_asset_name() {
  local platform="$1"
  local version="$2"
  case "$platform" in
    linux-x86_64)   printf 'amazon-corretto-%s-x64-linux-jdk.tar.gz\n' "$version" ;;
    linux-aarch_64) printf 'amazon-corretto-%s-aarch64-linux-jdk.tar.gz\n' "$version" ;;
    osx-aarch_64)   printf 'amazon-corretto-%s-aarch64-macos-jdk.tar.gz\n' "$version" ;;
    osx-x86_64)     printf 'amazon-corretto-%s-x64-macos-jdk.tar.gz\n' "$version" ;;
    windows-x86_64) printf 'amazon-corretto-%s-x64-windows-jdk.zip\n' "$version" ;;
    *)
      echo "Unsupported target platform: $platform" >&2
      exit 1
      ;;
  esac
}

find_jdk_home() {
  local root_dir="$1"
  local jmods_dir
  jmods_dir="$(find "$root_dir" -maxdepth 4 -type d -name jmods | head -n 1)"
  if [[ -z "$jmods_dir" ]]; then
    return 1
  fi
  dirname "$jmods_dir"
}

cache_dir="${TMPDIR:-/tmp}/kinetic-merge-corretto-cache"
dest_dir=""
offline="false"
specs=()

while [[ $# -gt 0 ]]; do
  case "$1" in
    --cache-dir)
      [[ $# -ge 2 ]] || usage
      cache_dir="$2"
      shift 2
      ;;
    --dest-dir)
      [[ $# -ge 2 ]] || usage
      dest_dir="$2"
      shift 2
      ;;
    --offline)
      offline="true"
      shift
      ;;
    -h|--help)
      usage
      ;;
    -*)
      echo "Unknown option: $1" >&2
      usage
      ;;
    *)
      specs+=("$1")
      shift
      ;;
  esac
done

[[ -n "$dest_dir" && ${#specs[@]} -gt 0 ]] || usage

mkdir -p "$cache_dir/unpacked" "$dest_dir"
# Resolve absolute paths so symlinks remain valid regardless of working directory.
cache_dir="$(cd "$cache_dir" && pwd)"
dest_dir="$(cd "$dest_dir" && pwd)"

for spec in "${specs[@]}"; do
  if [[ "$spec" != *=* ]]; then
    echo "Invalid spec '$spec' (expected <platform>=<version> or <alias>:<platform>=<version>)." >&2
    exit 1
  fi

  lhs="${spec%%=*}"
  version="${spec#*=}"

  if [[ "$lhs" == *:* ]]; then
    alias_name="${lhs%%:*}"
    platform="${lhs#*:}"
  else
    alias_name="$lhs"
    platform="$lhs"
  fi

  if [[ "$platform" == "host" ]]; then
    platform="$(detect_host_platform)"
  fi

  asset_name="$(corretto_asset_name "$platform" "$version")"
  download_url="https://corretto.aws/downloads/latest/${asset_name}"
  sha256_url="https://corretto.aws/downloads/latest_sha256/${asset_name}"

  if [[ "$offline" == "true" ]]; then
    echo "Resolving cached Corretto JDK ${version} for ${platform} (offline mode)..."
    unpacked_dir="$(find "${cache_dir}/unpacked" -maxdepth 1 -type d -name "${platform}-${version}-*" | sort | tail -n 1)"
    if [[ -z "$unpacked_dir" ]] || ! jdk_home="$(find_jdk_home "$unpacked_dir")"; then
      echo "Error: no cached Corretto JDK ${version} for ${platform} found under ${cache_dir}/unpacked." >&2
      exit 1
    fi
    echo "  Cache hit (offline): ${unpacked_dir}"
  else
    echo "Resolving Corretto JDK ${version} for ${platform} (${asset_name})..."
    expected_sha256="$(curl -fsSL --retry 3 --retry-delay 2 "$sha256_url" | tr -d '[:space:]')"
    if [[ ! "$expected_sha256" =~ ^[0-9a-fA-F]{64}$ ]]; then
      echo "Unexpected SHA-256 response from ${sha256_url}: '${expected_sha256}'" >&2
      exit 1
    fi

    unpacked_dir="${cache_dir}/unpacked/${platform}-${version}-${expected_sha256}"

    if [[ -d "$unpacked_dir" ]] && jdk_home="$(find_jdk_home "$unpacked_dir")"; then
      echo "  Cache hit: ${unpacked_dir}"
    else
      work_dir="$(mktemp -d "${cache_dir}/work.XXXXXX")"
      trap 'rm -rf "$work_dir"' EXIT

      archive_path="${work_dir}/${asset_name}"
      extract_dir="${work_dir}/extract"
      mkdir -p "$extract_dir"

      echo "  Downloading ${download_url}..."
      curl -fsSL --retry 3 --retry-delay 2 "$download_url" -o "$archive_path"

      actual_sha256="$(compute_sha256 "$archive_path")"
      if [[ "$(printf '%s' "$actual_sha256" | tr '[:upper:]' '[:lower:]')" != "$(printf '%s' "$expected_sha256" | tr '[:upper:]' '[:lower:]')" ]]; then
        echo "SHA-256 mismatch for ${asset_name}: expected ${expected_sha256}, got ${actual_sha256}" >&2
        exit 1
      fi
      echo "  SHA-256 verified (${actual_sha256:0:12}...)"

      case "$asset_name" in
        *.tar.gz) tar -xzf "$archive_path" -C "$extract_dir" ;;
        *.zip)    unzip -q "$archive_path" -d "$extract_dir" ;;
        *)
          echo "Unsupported archive extension: $asset_name" >&2
          exit 1
          ;;
      esac

      if ! find_jdk_home "$extract_dir" >/dev/null; then
        echo "Error: unpacked ${asset_name} does not contain a 'jmods' directory (required for cross-platform jlink; check JEP 493 packaging)." >&2
        exit 1
      fi

      rm -rf "$unpacked_dir"
      mv "$extract_dir" "$unpacked_dir"
      rm -rf "$work_dir"
      trap - EXIT

      jdk_home="$(find_jdk_home "$unpacked_dir")"
    fi
  fi

  link_path="${dest_dir}/${alias_name}"
  rm -rf "$link_path"
  ln -s "$jdk_home" "$link_path"
  echo "  Ready: ${link_path} -> ${jdk_home}"
done
