# Incremental STAR container builds

GitHub Actions and Jenkins both call [build-star.sh](build-star.sh).
Main and PR builds use the latest available Cons snapshot for their ROOT
and compiler combination, for example
`ghcr.io/star-bnl/star-sw:cons-main-root6-gcc485`. The script pins the
snapshot by digest for the duration of the build.

Each build starts with a fresh checkout. Cons checks the signature of
each target against the mounted cache and builds any misses. There is
no repository fingerprint, revision comparison or expiration. A missing
snapshot leaves ccache available. Release branches and tags use plain
builds.

- PRs use the snapshot read-only and keep separate compiler caches.
- Main copies hits and new outputs into a fresh cache. Only targets
  requested by this build carry forward. The runtime and cache images
  are exported separately from the same BuildKit stage.

`Using Cons snapshot` identifies the input image. `Retrieved ... from cache`
shows actual reuse. Correctness depends on the inputs Cons tracks. A
missing dependency or a toolchain change invisible to Cons can result in
stale outputs. To compare against a build without native reuse, run this
from a fresh checkout.

```bash
bash ci/build-star.sh plain root6 gcc485 --load --tag star-sw:local
```
