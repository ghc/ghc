# Tests for code generator and CMM parser

# Only the LLVM code generator consistently forces the alignment of
# memcpy operations
test('T8131', [cmm_src, only_ways(llvm_ways)], compile_fail, ['-no-hs-main'])

def check_bounds_msg_only(s):
    """ Keep only the -fcheck-prim-bounds message: its "<prog>: " prefix depends
    on the binary's path, and a stack trace or a line about the abort may follow. """
    m = re.search(r'invalid arguments to .*\(-fcheck-prim-bounds\):\n    .*\n', s)
    return m.group(0) if m else s

check_bounds_opts = [
    omit_ghci, exit_code(127 if opsys('mingw32') else 134),
    normalise_errmsg_fun(check_bounds_msg_only),
    when(js_arch(), ignore_stderr)] # The JS backend emits no message

# opts is a parameter because, with Python 3.12, functions here can't see this
# file's variables (#27193).
def check_bounds_test(name, opts=check_bounds_opts):
    """ A -fcheck-prim-bounds test that is expected to fail. """
    test(name, opts, compile_and_run, ['-fcheck-prim-bounds'])

check_bounds_test('CheckBoundsWriteArray') # Check past end
check_bounds_test('CheckBoundsIndexArray') # Check past end
check_bounds_test('CheckBoundsReadSmallArray') # Check before start
check_bounds_test('CheckBoundsReadInt8Array')
check_bounds_test('CheckBoundsReadInt64Array')  # read past end
check_bounds_test('CheckBoundsReadWord64Array') # read before start
check_bounds_test('CheckBoundsReadWord8ArrayAsInt32')  # Check last byte
check_bounds_test('CheckBoundsReadWord8ArrayAsWord32') # Check first byte
check_bounds_test('CheckBoundsCopyByteArray')
check_bounds_test('CheckBoundsCompareByteArray')  # Check last byte, 2nd array
check_bounds_test('CheckBoundsCompareByteArray2') # Check first byte, 1st array
check_bounds_test('CheckBoundsCompareByteArray3') # Check negative length
check_bounds_test('CheckOverlapCopyByteArray')
check_bounds_test('CheckOverlapCopyAddrToByteArray')
check_bounds_test('T26958')

# The reported module is the one containing the failing primop (T26964ModuleA),
# not the Main module that calls it.
test('T26964Module',
     check_bounds_opts + [extra_files(['T26964ModuleA.hs'])],
     multimod_compile_and_run, ['T26964Module', '-fcheck-prim-bounds'])
