"""Fingerprint the Docker source tree before cons generates any files.

Let cons track edits to existing translation units. Include everything else
(in particular headers and generators) because its include scanner cannot
resolve every dependency, for example a macro-expanded #include.
"""
import hashlib
import os
import stat


def cache_key():
    key = hashlib.sha256()
    for directory, dirs, files in os.walk(b'.'):
        dirs.sort()
        for name in sorted(dirs + files):
            path = os.path.join(directory, name)
            mode = os.lstat(path).st_mode
            key.update(path + b'\0' + str(mode).encode() + b'\0')
            if stat.S_ISLNK(mode):
                key.update(os.readlink(path) + b'\0')
            elif stat.S_ISREG(mode) and not name.endswith((b'.cxx', b'.cpp', b'.cc', b'.c')):
                with open(path, 'rb') as source:
                    key.update(hashlib.sha256(source.read()).digest())
    return key.hexdigest()


if __name__ == '__main__':
    print(cache_key())
