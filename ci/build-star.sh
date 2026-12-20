#!/usr/bin/env bash
# Shared by Jenkins and GitHub Actions. Remaining arguments select runtime outputs.
set -euo pipefail
mode=$1
starenv=$2
compiler=$3
shift 3
variant="$starenv-$compiler"
cache="${IMAGE_PREFIX:-ghcr.io/star-bnl/star-sw}:cons-main-$variant"
# GHCR cleanup deletes untagged manifests. Keep each single-platform export
# self-contained instead of creating an index with untagged child manifests.
args=(--progress plain --provenance=false --build-arg "starenv=$starenv" --build-arg "compiler=$compiler")

# Resolve moving tags once. Both export targets must use the same toolchain,
# and the reader must check the very image it mounts.
pin() {
  local digest
  digest=$(docker buildx imagetools inspect "$1" | awk '$1 == "Digest:" {print $2}') || return 1
  [[ $digest =~ ^sha256:[a-f0-9]{64}$ ]] || return 1
  echo "$1@$digest"
}

if [[ $mode == main || ( $mode == pr && -n ${CONS_REVISION:-} ) ]]; then
  spack=$(sed -n 's/^ARG STAR_SPACK=//p' Dockerfile)
  if base=$(pin "$spack-$variant"); then
    args+=(--build-arg "STAR_IMAGE=$base")
  elif [[ $mode == main ]]; then
    echo "Cannot publish a baseline without a pinned toolchain" >&2
    exit 1
  fi
fi

case "$mode" in
  main)
    args+=(--build-arg CONS_SEED=1 --build-arg "CONS_REVISION=${CONS_REVISION:?}"
           --build-arg CCACHE_NAMESPACE=star-sw-main)
    ;;
  pr)
    args+=(--build-arg "CCACHE_NAMESPACE=star-sw-pr-${PR_NUMBER:?}")
    if [[ -n ${base:-} && -n ${CONS_REVISION:-} ]] && snapshot=$(pin "$cache"); then
      args+=(--build-arg "CONS_IMAGE=$snapshot" --build-arg "CONS_REVISION=$CONS_REVISION")
    else
      echo "No matching main snapshot available, building with ccache only"
    fi
    ;;
  plain) ;;
  *) echo "Expected main, pr or plain" >&2; exit 2 ;;
esac

docker buildx build "${args[@]}" "$@" .
if [[ $mode == main ]]; then
  # The build stage is identical, so BuildKit can export the cache without recompiling.
  docker buildx build "${args[@]}" --target cons-cache --tag "$cache" --push .
fi
