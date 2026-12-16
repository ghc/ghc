# Tests for code generator and CMM parser

# Only the LLVM code generator consistently forces the alignment of
# memcpy operations
test('T8131', [cmm_src, only_ways(llvm_ways)], compile_fail, ['-no-hs-main'])

def check_bounds_test(name):
    """ A -fcheck-prim-bounds test that is expected to fail. """
    test(name,
         [ignore_stderr, omit_ghci, exit_code(127 if opsys('mingw32') else 134)],
         compile_and_run, ['-fcheck-prim-bounds'])

check_bounds_test('CheckBoundsWriteArray') # Check past end
check_bounds_test('CheckBoundsIndexArray') # Check past end
check_bounds_test('CheckBoundsReadSmallArray') # Check before start
check_bounds_test('CheckBoundsCasArray') # Check past end
check_bounds_test('CheckBoundsCasSmallArray') # Check before start
check_bounds_test('CheckBoundsCloneMutableArray') # Inline
check_bounds_test('CheckBoundsThawArray') # Out-of-line
check_bounds_test('CheckBoundsFreezeSmallArray') # Inline
check_bounds_test('CheckBoundsCloneSmallMutableArray') # Out-of-line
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

def bounds_assert_msg_only(s):
    m = re.search(r'Out-of-bounds array access.*?library code\.\n', s, re.S)
    return re.sub(r'file \S+, line \d+', 'file <file>, line <line>', m.group(0)) if m else s

# The debug RTS checks out-of-line array primops without -fcheck-prim-bounds.
test('T21958',
     [only_ways(['normal']), js_skip, exit_code(127 if opsys('mingw32') else 134),
      normalise_errmsg_fun(bounds_assert_msg_only)],
     compile_and_run, ['-debug'])

# Unlike the check_bounds_test cases above, these tests pin down the exact
# -fcheck-prim-bounds error message. Keep only the message itself: its
# "<prog>: " prefix depends on the binary's path, and the shell may add a line
# about the abort.
def check_bounds_msg_only(s):
    m = re.search(r'-fcheck-prim-bounds check failed.*?library code\.\n', s, re.S)
    return m.group(0) if m else s

# Skipped on the JS backend, which emits no message.
check_bounds_msg_opts = [
    omit_ghci, js_skip, exit_code(127 if opsys('mingw32') else 134),
    normalise_errmsg_fun(check_bounds_msg_only)]

test('T26964', check_bounds_msg_opts, compile_and_run, ['-fcheck-prim-bounds']) # Single index
test('T26964b', check_bounds_msg_opts, compile_and_run, ['-fcheck-prim-bounds']) # Range
test('T26964c', check_bounds_msg_opts, compile_and_run, ['-fcheck-prim-bounds']) # Negative length
# The reported module is the one containing the failing primop (T26964ModuleA),
# not the Main module that calls it.
test('T26964Module',
     check_bounds_msg_opts + [extra_files(['T26964ModuleA.hs'])],
     multimod_compile_and_run, ['T26964Module', '-fcheck-prim-bounds'])
