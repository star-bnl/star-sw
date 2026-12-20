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

The fingerprint allows edits to existing `.c`, `.cc`, `.cpp` and `.cxx`
files. Cons decides which objects and libraries to rebuild. Other file
changes, including headers, generators, added or removed files and build
rules, invalidate the snapshot. This conservative rule covers dependencies
such as macro-expanded includes that the cons scanner can miss. It also
means a PR mixing a source edit with a documentation edit can miss the cache.

Look for `Reusing cons baseline` and `Retrieved ... from cache` in build
logs. A hit is copied into the build tree so installed libraries and ROOT
dictionaries still resolve after the read-only mount disappears. To compare
with an ordinary build, run the following from a clean repository checkout.

```bash
bash ci/build-star.sh plain root6 gcc485 --load --tag star-sw:local
```
