# Tests for CFFI/C2FFI

Run them with

```lisp
(asdf:test-system "cffi-tests/c2ffi")
```

or, to get the names of the failed tests back,
`(cffi-tests/c2ffi:run-c2ffi-tests)` after loading the system.

The system turns `c2ffi-test.h` into bindings through a
`:cffi/c2ffi-file` component, like a project using CFFI/C2FFI would,
and calls into `libc2ffitest.c` with them.  It doesn't need c2ffi:
the spec files c2ffi made from the header are checked in, for

- `x86_64-pc-linux-gnu`
- `i686-pc-linux-gnu` (CMUCL)
- `aarch64-pc-linux-gnu`
- `aarch64-apple-darwin9`
- `x86_64-pc-windows-msvc`
- `aarch64-pc-windows-msvc`

On any other architecture, loading the system runs c2ffi to make the
missing spec.  The test that runs c2ffi itself, checking that the spec
for the local architecture is up to date with the header, is left out
when there is no `c2ffi` on the `PATH`, unless the environment
variable `CFFI_TESTS_REQUIRE_C2FFI` is set, in which case it fails.

## Regenerating the spec files

After changing `c2ffi-test.h`, with c2ffi installed, delete the old
specs and have CFFI/C2FFI make them all, from the top of the CFFI
checkout:

```sh
rm tests/c2ffi/c2ffi-test.*.spec tests/c2ffi/c2ffi-test.*.lisp
sbcl --eval '(asdf:load-system "cffi/c2ffi")' \
     --eval '(cffi/c2ffi:generate-spec "cffi-tests/c2ffi")' \
     --quit
# The specs record where the header was; keep that path relative.
sed -i "s|$PWD/||g" tests/c2ffi/c2ffi-test.*.spec
```

`generate-spec` makes a spec for each architecture in the component's
`:target-archs`, and for the local one.  The checked-in ones were made with c2ffi built from
its `llvm-18.1.0` branch, the one CI builds, so that the CI job that
compares them with c2ffi's output sees no difference.
