[![CI](https://github.com/cffi/cffi/actions/workflows/ci.yml/badge.svg?branch=master)](https://github.com/cffi/cffi/actions/workflows/ci.yml)

# What

CFFI, the Common Foreign Function Interface, purports
to be a portable FFI for Common Lisp. It abstracts away the
differences between the API of the native FFI's of the various Common
Lisp implementations.

# How

The CFFI library is composed of a Lisp-implementation-specific backend
in the CFFI-SYS package, and a portable frontend in the CFFI package.

The CFFI-SYS backend package defines a low-level interface to the
native FFI support in the Lisp implementation. It offers operators for
allocating and dereferencing foreign memory, calling foreign
functions, and loading shared libraries.

The CFFI frontend provides a more comfortable, declarative interface
for defining foreign functions, structures, typedefs, enumerated
types, etc. It is implemented in portable ANSI CL making use of the
low-level operators exported by CFFI-SYS.

The CFFI-FSBV (Foreign Structures By Value) subsystem loads support
for passing and returning structs by value. Implementations without
native support fall back to CFFI-FSBV-LIBFFI, which requires
[libffi](https://sourceware.org/libffi/). CFFI-LIBFFI is kept as a
deprecated compatibility alias for CFFI-FSBV.

Evergreen Common Lisp (EGCL) uses its native `EGCL-FFI` for scalar and
by-value calls. Load `cffi-fsbv` for structures and unions. The backend
checks aggregate sizes, alignments and offsets at macroexpansion.
EGCL provides scalar callbacks on Linux x86-64 and in its Windows x64
preview. The CFFI backend has been tested on Linux x86-64. Callbacks
can reenter Lisp during direct foreign calls. EGCL rejects callbacks
from C-created threads and from calls deferred while other Lisp threads
run. Reload external libraries after restoring an image.

`with-pointer-to-vector-data` copies specialized vectors of signed or
unsigned 8-, 16-, 32- and 64-bit integers and single or double floats to
foreign memory. It writes changes back on exit. The pointer is valid only
within the body. Unsupported element types signal a type error.

The CFFI/C2FFI subsystem generates CFFI bindings from C header files,
using [c2ffi](https://github.com/rpav/c2ffi).

Please consult [the
manual](http://common-lisp.net/project/cffi/manual/html_node/) for
further details, including installation instructions.

# Where

Please visit [Github](https://github.com/cffi/cffi/issues) for bug
reports, feature suggestions, the latest version, and to send your
contributions. CFFI also has a [mailing
list](https://mailman.common-lisp.net/listinfo/cffi-devel), and a
project page at [cffi.common-lisp.dev](https://cffi.common-lisp.dev/).
