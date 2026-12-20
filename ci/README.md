# Incremental STAR container builds

GitHub Actions and Jenkins share [build-star.sh](build-star.sh) and the
[Dockerfile](../Dockerfile). The container publishing jobs on pushes to
`main` build a fresh STAR tree for each ROOT and compiler combination. They
export the runtime image, then reuse the same BuildKit stage to publish
a second image, for example `ghcr.io/star-bnl/star-sw:cons-main-root6-gcc485`.
That image contains only the native cons cache and a compatibility key.
It has no entry point. The normal runtime image contains neither the
cache nor the intermediate object files.

PR jobs only read the cache. They use the checked-out PR sources and pin
the cache and star-spack images by digest. GitHub supplies the PR base SHA.
Jenkins uses the fetched `origin/main` SHA. The cache key must match that
SHA, the toolchain image, platform, ROOT/compiler combination and source
tree fingerprint. A missing tag, another target branch, a mismatched key
or a stale snapshot falls back to the usual build with ccache. While a
new main build runs, PRs can therefore miss the cache. Each Jenkins PR
has a separate ccache namespace. Main builds never use the PR caches.

Cons handles edits to existing C/C++ source and header files ending in
`.c`, `.cc`, `.cpp`, `.cxx`, `.h`, `.hh`, `.hpp` or `.hxx`. The snapshot
still requires matching file paths, modes, symlink targets and content
for other files, including build scripts, ROOT link definitions and IDL.
Any change under `mgr/` or `ci/` invalidates it.

Cons can miss dependencies such as `#include HEADER`. If the fingerprint
detects such an include, `#include_next` or `#import` in the scanned file
types, it also checks the content of all candidate sources and headers.
This guard covers common non-literal directives. It cannot validate every
preprocessor construct or dependency of a code generator.

Look for `Reusing cons baseline` and `Retrieved ... from cache` in build
logs. A hit is copied into the build tree so installed libraries and ROOT
dictionaries still resolve after the read-only mount disappears. To compare
with an ordinary build, run the following from a clean repository checkout.

```bash
bash ci/build-star.sh plain root6 gcc485 --load --tag star-sw:local
```
