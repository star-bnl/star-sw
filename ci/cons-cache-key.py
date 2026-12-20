"""Fingerprint the Docker source tree before cons generates any files.

Let Cons track edits to existing C/C++ sources and ordinary headers.
Keep changes to build rules, generators, ROOT link definitions, paths,
modes and symlink targets in the global key.
"""
import hashlib
import os
import re
import stat


TRACKED_BY_CONS = (b'.c', b'.cc', b'.cpp', b'.cxx', b'.h', b'.hh', b'.hxx', b'.hpp')
# Cons scans literal #include directives. Fall back to checking all candidate
# files if a non-literal include or another unsupported directive is present.
UNSUPPORTED = re.compile(
    br'^[ \t]*#[ \t]*(?:include\b(?![ \t]*[<"])|include_next\b|import\b)',
    re.MULTILINE)


def cache_key():
    key = hashlib.sha256(b'cons-literal-includes-v2\0')
    candidates = hashlib.sha256()
    conservative = False
    for directory, dirs, files in os.walk(b'.'):
        dirs.sort()
        for name in sorted(dirs + files):
            path = os.path.join(directory, name)
            mode = os.lstat(path).st_mode
            key.update(path + b'\0' + str(mode).encode() + b'\0')
            if stat.S_ISLNK(mode):
                key.update(os.readlink(path) + b'\0')
            elif stat.S_ISREG(mode):
                with open(path, 'rb') as source:
                    content = source.read()
                digest = hashlib.sha256(content).digest()
                if (name.endswith(TRACKED_BY_CONS) and b'LinkDef' not in name
                        and not name.startswith(b'Conscript')
                        and not path.startswith((b'./mgr/', b'./ci/'))):
                    candidates.update(digest)
                else:
                    key.update(digest)
                if not conservative and name.endswith(TRACKED_BY_CONS + (
                        b'.C', b'.H', b'.inc', b'.icc', b'.inl', b'.tcc', b'.F')):
                    conservative = UNSUPPORTED.search(content) is not None
    if conservative:
        key.update(b'conservative\0' + candidates.digest())
    return key.hexdigest()


if __name__ == '__main__':
    print(cache_key())
