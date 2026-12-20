# syntax=docker/dockerfile:latest

ARG starenv=root6

# Pick one from [gcc485, gcc11]
ARG compiler=gcc485

ARG STAR_SPACK=ghcr.io/star-bnl/star-spack:0.4.1
ARG STAR_IMAGE=${STAR_SPACK}-${starenv}-${compiler}
ARG CONS_IMAGE=scratch

FROM ${CONS_IMAGE} AS cons-input
FROM ${STAR_IMAGE} AS base

ENV NODEBUG=yes
ENV STAR=/star-sw
ENV STAR_LIB=$STAR/.${STAR_HOST_SYS}/LIB
ENV STAR_BIN=$STAR/.${STAR_HOST_SYS}/BIN
ENV STAR_SYS=x8664_sl7
ENV PATH=$STAR_BIN:$STAR/mgr:$PATH
ENV LD_LIBRARY_PATH=./.${STAR_HOST_SYS}/LIB:$STAR_LIB:$LD_LIBRARY_PATH
ENV ROOT_INCLUDE_PATH=$STAR/.${STAR_HOST_SYS}/include

WORKDIR ${STAR}
SHELL ["/bin/bash", "-l", "-c"]

FROM base AS build
ARG starenv
ARG compiler
ARG STAR_IMAGE
ARG TARGETPLATFORM
ARG CCACHE_NAMESPACE=star-sw-ccache
ARG CONS_SEED=0
ARG CONS_REVISION
ARG BUILD_STAR=yes
ARG CLEAN_O=yes
COPY . ${STAR}

RUN --mount=type=bind,from=cons-input,target=/cons-input \
    --mount=type=cache,id=${CCACHE_NAMESPACE}-${starenv}-${compiler},target=/ccache,sharing=locked <<'EOF'
	set -e
	if [ "$BUILD_STAR" != "yes" ]; then
		exit 0
	fi

	module load ccache-4.3
	export CCACHE_DIR=/ccache
	cat >/tmp/ccache.cons <<'CONS'
my $compiler = 'env CCACHE_DIR=/ccache CCACHE_COMPILERCHECK=content CCACHE_SLOPPINESS=time_macros ccache';
Override '\.o$', CC => "$compiler gcc", CXX => "$compiler g++";
CONS
	# Only main produces cache entries. Each PR gets a read-only snapshot.
	if [[ -n "$CONS_REVISION" ]]; then
		tree=$(python ci/cons-cache-key.py)
		key="v1 $CONS_REVISION $STAR_IMAGE $TARGETPLATFORM $starenv $compiler $tree"
		if [[ "$CONS_SEED" == 1 ]]; then
			mkdir -p /cons-out/cache
			echo "$key" > /cons-out/key
			echo 'script::UseCache("/cons-out/cache") or die "no output cache";' >> /tmp/ccache.cons
		elif [[ -d /cons-input/cache && -f /cons-input/key && "$(cat /cons-input/key)" == "$key" ]]; then
			echo "Reusing cons baseline $CONS_REVISION"
			echo 'script::UseCache("/cons-input/cache", "readonly") or die "no input cache";' >> /tmp/ccache.cons
		else
			echo "Incompatible cons baseline, building with ccache only"
		fi
	fi
	ccache --zero-stats
	cons -o /tmp/ccache.cons EXTRA_CXXFLAGS=""
	ccache --show-stats
	rm /tmp/ccache.cons
	if [ "$CLEAN_O" = "yes" ]; then
		find ".$STAR_HOST_SYS" -name '*.o' -delete
	fi
EOF

FROM scratch AS cons-cache
COPY --from=build /cons-out/ /

FROM base AS runtime
COPY --from=build /star-sw/ /star-sw/
COPY --chmod=0755 <<-"EOF" /opt/entrypoint.sh
	#!/bin/bash -l
	set -e
	install $STAR/StRoot/macros/.rootrc .
	exec "$@"
EOF

ENTRYPOINT ["/opt/entrypoint.sh"]
CMD ["/bin/bash"]
