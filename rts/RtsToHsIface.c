/*
 * (c) The GHC Team, 2025-2026
 *
 * RTS/ghc-internal interface
 *
 *
 * Note [RTS/ghc-internal interface]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 *
 * The runtime system depends upon a variety of symbols defined by Haskell
 * modules living in `ghc-internal`. To avoid cyclic dependencies between
 * ghc-internal and the RTS, these symbols are referenced indirectly via the
 * the `HsIface` structure (specifically `ghc_hs_iface`):
 *
 *     struct HsIface {
 *         StgClosure *runIO; // GHC.Internal.TopHandler.runIO
 *         StgClosure *Z0T; // GHC.Internal.Tuple.()
 *         // etc.
 *     };
 *
 * `ghc_hs_iface` is initialized via the `init_ghc_hs_iface` function
 * in `ghc-internal` cbits, when it is invoked by `hs_init_ghc` during
 * GHC RTS initialization:
 *
 *     struct HsIface the_hs_iface = {
 *         .runIO = &ghczminternal_GHCziInternalziTopHandler_runIO_closure,
 *         .Z0T = &ghczminternal_GHCziInternalziTuple_Z0T_closure,
 *         // etc.
 *     };
 *
 *     void init_ghc_hs_iface(void) {
 *         ghc_hs_iface = &the_hs_iface;
 *     }
 *
 * This effectively breaks the RTS's link-time dependency, replacing it with a
 * run-time dependency at the cost of an indirection. It also has the pleasant
 * side-effect of making the interface between the RTS and `ghc-internal`
 * explicit.
 *
 * When GHC links an executable that includes the RTS, it passes the linker
 * flag `-u init_ghc_hs_iface`. The flag makes the executable refer to
 * `init_ghc_hs_iface`, so that the linker always includes ghc-internal's
 * definition of it. Without the flag, the linker could leave the definition
 * out in two cases:
 *
 *  - When linking statically, the linker only takes the members of
 *    `libHSghc-internal.a` that define symbols it already needs. If the RTS's
 *    library comes after ghc-internal's on the command line, nothing needs
 *    `init_ghc_hs_iface` yet when the linker reads ghc-internal's archive.
 *
 *  - On macOS, GHC links with `-dead_strip_dylibs`, which drops the dylibs
 *    that nothing in the executable refers to. A program whose main is
 *    written in C may refer to nothing in ghc-internal, so its dylib would
 *    be dropped, and the call to `init_ghc_hs_iface` would fail at run time.
 *
 * Why are we doing this in GHC rather than simply adding `-u
 * init_ghc_hs_iface` to ld-options in rts.cabal? That would be better, but
 * unfortunately Cabal will fail to configure the rts package with the -u
 * flag in ld-options because it tries to link a test program with the
 * ld-options and that fails on MacOS X (see #26152 and #26166). Arguably
 * this should be fixed in Cabal and then the -u flag could be moved to
 * rts.cabal.
 *
 * CAUTION: there may be constructors invoked before hs_init_ghc, and
 * those constructors will see an uninitialized ghc_hs_iface! For now
 * we're fine: when GHC generates a constructor that references
 * certain closures or info tables, the generated references don't go
 * through ghc_hs_iface redirection, and they are not forward
 * references to other objects not compiled yet. Still, always keep
 * the no-ghc_hs_iface restriction in mind when doing work related to
 * constructors, be it the compiler-generated ones or explicitly
 * written ones in RTS.
 */

#include "Rts.h"

// This captures the symbols provided by ghc-internal which
// are needed by the RTS.
HsIface *ghc_hs_iface = NULL;
