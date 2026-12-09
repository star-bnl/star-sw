# syntax=docker/dockerfile:latest

ARG starenv=root6

# Pick one from [gcc485, gcc11]
ARG compiler=gcc485

FROM ghcr.io/star-bnl/star-spack:0.4.1-${starenv}-${compiler}

ARG compiler

ENV NODEBUG=yes
ENV STAR=/star-sw
ENV STAR_LIB=$STAR/.${STAR_HOST_SYS}/LIB
ENV STAR_BIN=$STAR/.${STAR_HOST_SYS}/BIN
ENV STAR_SYS=x8664_sl7
ENV PATH=$STAR_BIN:$STAR/mgr:$PATH
ENV LD_LIBRARY_PATH=./.${STAR_HOST_SYS}/LIB:$STAR_LIB:$LD_LIBRARY_PATH
ENV ROOT_INCLUDE_PATH=$STAR/.${STAR_HOST_SYS}/include

WORKDIR ${STAR}
COPY . ${STAR}

SHELL ["/bin/bash", "-l", "-c"]

ARG BUILD_STAR=yes
ARG CLEAN_O=yes

RUN <<EOF
	set -e
	if [ "$BUILD_STAR" = "yes" ]; then 
		[[ $compiler = "gcc485" ]] && EXTRA_CXXFLAGS="" || EXTRA_CXXFLAGS=""
		cons EXTRA_CXXFLAGS="$EXTRA_CXXFLAGS"
		if [ "$CLEAN_O" = "yes" ]; then
			find .$STAR_HOST_SYS -name *.o -exec rm '{}' \;
		fi
	fi
EOF

COPY --chmod=0755 <<-"EOF" /opt/entrypoint.sh
	#!/bin/bash -l
	set -e
	install $STAR/StRoot/macros/.rootrc .
	exec "$@"
EOF

ENTRYPOINT ["/opt/entrypoint.sh"]
CMD ["/bin/bash"]
