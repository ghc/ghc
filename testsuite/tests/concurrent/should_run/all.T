# -----------------------------------------------------------------------------
# These tests we do even for 'make fast'

test('conc003', normal, compile_and_run, [''])
test('conc006', normal, compile_and_run, [''])
test('conc027', normal, compile_and_run, [''])
test('conc051', normal, compile_and_run, [''])

if ('threaded1' in config.run_ways):
   only_threaded_ways = only_ways(['ghci','threaded1','threaded2', 'nonmoving_thr'])
else:
   only_threaded_ways = skip

test('conc069', only_threaded_ways, compile_and_run, [''])
test('conc069a', only_threaded_ways, compile_and_run, [''])
# this test gives slightly different results for non-threaded ways, so omit
# those for now.
test('conc070', [only_threaded_ways, all_available_io_managers], compile_and_run, [''])

test('conc071',
  [ omit_ways(concurrent_ways)
  , js_skip # JS RTS doesn't report the same cap/locked status
  ] , compile_and_run, [''])
test('conc072', only_ways(concurrent_ways), compile_and_run, [''])
test('conc073', all_available_io_managers, compile_and_run, [''])

test('T367_letnoescape',
     [run_timeout_multiplier(0.02), fragile_for(7297,['optllvm']),
     # wasm32 rts has no timer and scheduler always behaves as -C0,
     # see Note [No timer on wasm32] in rts. It'll be stuck in the
     # thread that infinitely loops, which is the expected behavior.
     when(arch('wasm32'), skip), all_available_io_managers],
     compile_and_run, ['-fno-omit-yields'])

test('T1980', normal, compile_and_run, [''])
test('T2910', all_available_io_managers, compile_and_run, [''])
test('T2910a', all_available_io_managers, compile_and_run, [''])
test('T3279', normal, compile_and_run, [''])

# This test takes a long time with the default context switch interval
test('T3429', [ extra_run_opts('+RTS -C0.001 -RTS'),
                req_ghc_with_threaded_rts,
                unless(unregisterised(), extra_ways(['debug_numa'])),
                when(opsys('mingw32'), fragile_for(28249, ['debug_numa'])), all_available_io_managers ],
     compile_and_run, [''])

# without -O, goes into an infinite loop
# times out with ghci
test('T4030', [omit_ghci, all_available_io_managers], compile_and_run, ['-O'])

test('throwto002', [js_fragile(24259), all_available_io_managers], compile_and_run, [''])
test('throwto003', all_available_io_managers, compile_and_run, [''])

test('mask001', normal, compile_and_run, [''])
test('mask002', [js_broken(22261), all_available_io_managers], compile_and_run, [''])

test('async001', all_available_io_managers, compile_and_run, [''])

test('numsparks001', only_ways(['threaded1']), compile_and_run, [''])

test('T4262', [ skip, # skip for now, it doesn't give reliable results
                only_ways(['threaded1']),
                unless(opsys('linux'),skip) ],
              compile_and_run, [''])

test('T4813', all_available_io_managers, compile_and_run, [''])
test('T4811', normal, compile_and_run, [''])

test('allowinterrupt001', normal, compile_and_run, [''])

# try hard to provoke the error by running the test 100 times
test('T5558',
     [ only_ways(concurrent_ways),
       cmd_wrapper(
         lambda c: "for i in %s; do %s || break; done"  %
           (" ".join(str(i) for i in range(1,101)), c)) ],
     compile_and_run, [''])

test('T5421', all_available_io_managers, compile_and_run, [''])
test('T5611', [fragile(12751), all_available_io_managers], compile_and_run, [''])
test('T5611a', [fragile(12751), all_available_io_managers], compile_and_run, [''])
test('T5238', normal, compile_and_run, [''])
test('T5866', [exit_code(1), all_available_io_managers], compile_and_run, [''])

test('readMVar1', normal, compile_and_run, [''])
test('readMVar2', normal, compile_and_run, [''])
test('readMVar3', normal, compile_and_run, [''])
test('tryReadMVar1', normal, compile_and_run, [''])
test('tryReadMVar2', normal, compile_and_run, [''])

test('T7970', all_available_io_managers, compile_and_run, [''])
test('AtomicPrimops', normal, compile_and_run, [''])

# test uses 2 threads and yield, scheduling can vary with threaded2
test('threadstatus-9333', [fragile_for(16555, ['ghci', 'profthreaded']), omit_ways(concurrent_ways),
# wasm32 rts has no timer and scheduler always behaves as -C0. See
# Note [No timer on wasm32] in rts
when(arch('wasm32'), skip)], compile_and_run, [''])

test('T9379', normal, compile_and_run, [''])

# Skip the allocLimit* tests with the JS backend as it doesn't support
# setThreadAllocationCounter

test('allocLimit1', [exit_code(1), js_skip], compile_and_run, [''])
test('allocLimit2', js_skip, compile_and_run, [''])

# The non-threaded RTS on Windows doesn't handle throwing exceptions at I/O
# operations very well, and ends up duplicating the I/O, giving wrong results.
test('allocLimit3', [ when(opsys('mingw32'), only_ways(threaded_ways)),
                      js_skip,
                      exit_code(1) ], compile_and_run, [''])

test('allocLimit4', [ extra_run_opts('+RTS -xq300k -RTS'),
                      js_skip,
                      # ghci consumes part of set limit at startup
                      omit_ghci ],
                    compile_and_run, [''])

# -----------------------------------------------------------------------------
# These tests we only do for a full run

setTestOpts(when(fast(), skip))

test('conc001', normal, compile_and_run, [''])
test('conc002', normal, compile_and_run, [''])
test('conc004', normal, compile_and_run, [''])
test('conc007', extra_run_opts('+RTS -H128M -RTS'), compile_and_run, [''])
test('conc008', normal, compile_and_run, [''])
test('conc009', exit_code(1), compile_and_run, [''])
test('conc010', normal, compile_and_run, [''])

# conc012(ghci) needs a smaller stack, or it takes forever
test('conc012',
     [ extra_run_opts('+RTS -K8m -RTS')
     , js_skip # no stack overflow detection with the JS backend (yet)
     ],
     compile_and_run, [''])

test('conc013', normal, compile_and_run, [''])
test('conc014', all_available_io_managers, compile_and_run, [''])
test('conc015',
  [ when(arch("javascript"), fragile(22261)), # delays are flaky with the JS backend when the system is overloaded
    all_available_io_managers
  ], compile_and_run, [''])
test('conc015a', all_available_io_managers, compile_and_run, [''])
test('conc016', [omit_ways(concurrent_ways)  # see comment in conc016.hs
                , js_skip
                ],
                compile_and_run, [''])
test('conc017', all_available_io_managers, compile_and_run, [''])
test('conc017a', all_available_io_managers, compile_and_run, [''])
test('conc018', all_available_io_managers, compile_and_run, [''])
test('conc019', [extra_run_opts('+RTS -K16m -RTS'), all_available_io_managers], compile_and_run, [''])
test('conc020', all_available_io_managers, compile_and_run, [''])
test('conc021',
  [ omit_ghci, exit_code(1)
  , js_skip # foreign exports not supported yet
  ],
  compile_and_run, [''])
test('conc022', all_available_io_managers, compile_and_run, [''])

test('conc024', [when(opsys('mingw32'), fragile(17733)), all_available_io_managers], compile_and_run, [''])
test('conc025', normal, compile_and_run, [''])
test('conc026', all_available_io_managers, compile_and_run, [''])
test('conc028', normal, compile_and_run, [''])
test('conc029', normal, compile_and_run, [''])
test('conc030', extra_run_opts('+RTS -K4M -RTS'), compile_and_run, [''])

test('conc031', [exit_code(1), all_available_io_managers], compile_and_run, [''])

test('conc032', normal, compile_and_run, [''])
test('conc033', [when(config.have_ext_interp and not js_arch() and not wasm_arch(), extra_ways(['ghci-ext'])), all_available_io_managers], compile_and_run, [''])

# Omit for GHCi, because it just sits there waiting for you to press ^C
test('conc034', [
                 normal,
                 omit_ghci,
                 extra_run_opts('+RTS -C0 -RTS'),
                 js_skip, all_available_io_managers],
		compile_and_run, [''])

test('conc035', all_available_io_managers, compile_and_run, [''])

# conc036: now skipped entirely.  This test attempts to check that
# unsafe foreign calls block other threads, but doing that reliably is
# probably impossible.  The last straw was when it started failing on
# Windows around 7.4.x.
#
# OLD comments about hacks we tried to make it work:
#   Omit for GHCi: firstly GHCi doesn't have unsafe FFI calls, and secondly
#   the main thread cannot receive the deadlock exception because it can be
#   woken up by ^C.
#   Omit for threaded2: this test is really bogus and fails to do anything
#   sensible for more than one CPU.
#
test('conc036', skip, compile_and_run, [''])


# Interrupting foreign calls only makes sense if we are threaded
test('foreignInterruptible', [when(fast(), skip),
                              when(opsys('mingw32'),expect_fail),
                              when(unregisterised(), fragile(15467)),
                              fragile_for(18391, ['ghci', 'ghci-ext', 'ghci-ext-prof']),
                              # I don't think we support interrupting Sleep()
                              # on Windows.  --SDM
                              only_threaded_ways,
                              all_available_io_managers,
                              ],
      compile_and_run, [''])

test('conc037', [only_ways(['threaded1', 'threaded2', 'nonmoving_thr']), all_available_io_managers], compile_and_run, [''])
test('conc038', [only_ways(['threaded1', 'threaded2', 'nonmoving_thr']), all_available_io_managers], compile_and_run, [''])

# Omit for GHCi and for the JS backend, uses foreign export
# Omit for the threaded ways, because in this case the main thread is allowed to
# complete, which causes the child thread to be interrupted.
test('conc039', [omit_ways(ghci_ways + threaded_ways), js_skip], compile_and_run, [''])

# Omit for GHCi and for the JS backend, uses foreign export
test('conc040', [exit_code(1), omit_ghci, js_skip, all_available_io_managers], compile_and_run, [''])

# STM-related tests.
test('conc041', normal, compile_and_run, [''])
test('conc042', normal, compile_and_run, [''])
test('conc043', normal, compile_and_run, [''])
test('conc044', normal, compile_and_run, [''])
test('conc045', normal, compile_and_run, [''])

test('conc058', all_available_io_managers, compile_and_run, [''])

test('conc059',
     [only_ways(['threaded1', 'threaded2', 'nonmoving_thr']),
      pre_cmd('$MAKE -s --no-print-directory conc059_setup')],
     compile_and_run, ['conc059_c.c -no-hs-main'])

# This test sometimes just exits successfully
# when run the threaded2 way. The problem hasn't been diagnosed yet
test('conc064',
     [exit_code(1), all_available_io_managers],
     compile_and_run, [''])

test('conc065', [ignore_stdout, all_available_io_managers], compile_and_run, [''])
test('conc066', [ignore_stdout, all_available_io_managers], compile_and_run, [''])
test('conc067', [ignore_stdout, all_available_io_managers], compile_and_run, [''])

# omit threaded2, the behaviour of this test is non-deterministic with more
# than one CPU.
test('conc068', [ omit_ways(concurrent_ways), exit_code(1) ], compile_and_run, [''])

test('setnumcapabilities001',
     [ only_ways(['threaded1','threaded2', 'nonmoving_thr', 'profthreaded']),
       extra_run_opts('8 12 2000'),
       when(have_thread_sanitizer(), expect_broken(18808)),
       req_target_smp,
       req_ghc_smp,
       fragile(22989),
       all_available_io_managers
     ],
     compile_and_run, [''])

test('T21651',
     [ only_ways(['threaded1','threaded2', 'nonmoving_thr', 'profthreaded']),
       when(opsys('mingw32'),skip), # uses POSIX pipes
       when(opsys('darwin'),extra_run_opts('8 12 2000 100')),
       unless(opsys('darwin'),extra_run_opts('8 12 2000 200')), # darwin runners complain of too many open files
       req_target_smp,
       req_ghc_smp,
       all_available_io_managers
     ],
     compile_and_run, [''])

test('T21969',
     [ only_ways(['threaded1','threaded2', 'nonmoving_thr', 'profthreaded']),
       when(opsys('mingw32'),skip), # uses POSIX pipes
       extra_run_opts('50000'),
       run_timeout_multiplier(0.3), # default timeout seems to be 300, but lockups happen quickly
       req_target_smp,
       req_ghc_smp,
       all_available_io_managers,
     ],
     compile_and_run, [''])

# The IO manager has to stay consistent when the polling backend reports an
# error, and must not make threads uninterruptible while it does.  See #21969
# and the header of each test for what it covers.
#
#   T21969a  an exception out of closeFdWith must not wedge the callback tables
#   T21969b  closeFdWith must not run fd callbacks uninterruptibly masked
#   T21969c  a backend error must not abandon the close of an fd
#   T21969d  threadWait's cleanup must not replace the async exception
#   T21969e  a backend error must not take down the capability's IO manager
#   T21969f  the deregistration of threadWaitSTM must not throw either

test('T21969a',
     [ only_ways(['threaded1','threaded2', 'nonmoving_thr', 'profthreaded']),
       when(opsys('mingw32'),skip), # POSIX only
       all_available_io_managers,
     ],
     compile_and_run, [''])

test('T21969b',
     [ only_ways(['threaded1','threaded2', 'nonmoving_thr', 'profthreaded']),
       when(opsys('mingw32'),skip), # POSIX only
       all_available_io_managers,
     ],
     compile_and_run, [''])

test('T21969c',
     [ only_ways(['threaded1','threaded2', 'nonmoving_thr', 'profthreaded']),
       when(opsys('mingw32'),skip), # POSIX only
       all_available_io_managers,
     ],
     compile_and_run, [''])

test('T21969d',
     [ only_ways(['threaded1','threaded2', 'nonmoving_thr', 'profthreaded']),
       when(opsys('mingw32'),skip), # POSIX only
       all_available_io_managers,
     ],
     compile_and_run, [''])

test('T21969e',
     [ only_ways(['threaded1','threaded2', 'nonmoving_thr', 'profthreaded']),
       when(opsys('mingw32'),skip), # POSIX only
       run_timeout_multiplier(0.3),
       all_available_io_managers,
     ],
     compile_and_run, [''])

test('T21969f',
     [ only_ways(['threaded1','threaded2', 'nonmoving_thr', 'profthreaded']),
       when(opsys('mingw32'),skip), # POSIX only
       all_available_io_managers,
     ],
     compile_and_run, [''])

# 'registerFd_' must not trust the callback table alone.  See registerFd001.hs.
test('registerFd001',
     [ only_ways(['threaded1','threaded2', 'nonmoving_thr', 'profthreaded']),
       when(opsys('mingw32'),skip), # POSIX only
       all_available_io_managers,
     ],
     compile_and_run, [''])

test('hs_try_putmvar001',
     [
     when(opsys('mingw32'),skip), # uses pthread APIs in the C code
     only_ways(['threaded1', 'threaded2', 'nonmoving_thr']),
     req_c,
     all_available_io_managers
     ],
     compile_and_run,
     ['hs_try_putmvar001_c.c'])

# A benchmark for hs_try_putmvar() vs. foreign export
# This one should work for both threaded and non-threaded RTS
test('hs_try_putmvar002',
     [pre_cmd('$MAKE -s --no-print-directory hs_try_putmvar002_setup'),
      omit_ghci,
      req_c,
      extra_run_opts('1 8 10000')],
     compile_and_run, ['hs_try_putmvar002_c.c'])

# Another benchmark for hs_try_putmvar() vs. foreign export
test('hs_try_putmvar003',
     [
     when(opsys('mingw32'),skip), # uses pthread APIs in the C code
     pre_cmd('$MAKE -s --no-print-directory hs_try_putmvar003_setup'),
     only_ways(['threaded1', 'threaded2', 'nonmoving_thr']),
     req_c,
     extra_run_opts('1 16 32 100'),
     fragile_for(16361, ['threaded1'])
     ],
     compile_and_run,
     ['hs_try_putmvar003_c.c'])

# Check forkIO exception determinism under optimization
test('T13330', all_available_io_managers, compile_and_run, ['-O'])

test('T16761', normal, compile_and_run, [''])

# With WinIO, threadDelay catches the asynchronous exception and throws it
# again as a synchronous exception.
test('T26341', all_available_io_managers_except(['winio']), compile_and_run, [''])

# Test EINTR for async I/O interrupted by an exception (#26341)
# On Windows the non-threaded RTS reads an FD with asyncRead#. This uses the
# worker threads of the win32-legacy I/O manager, which WinIO does not start.
test('T26341a'
    # test uses pipe operations which are not supported by the JS/wasm backends
    , [when(arch('wasm32') or arch('javascript'), skip), all_available_io_managers_except(['winio'])]
    , compile_and_run, ['-package process'])

# Stress test: many threads repeatedly interrupt and re-enter async-blocked
# thunks (#26341). Before the fix, this would crash due to dangling
# StgAsyncIOResult pointers on the stack.
# No WinIO, for the same reason as T26341a.
test('T26341b'
    # test uses pipe operations which are not supported by the JS/wasm backends
    , [when(arch('wasm32') or arch('javascript'), skip), all_available_io_managers_except(['winio'])]
    , compile_and_run, ['-package process'])

# Scheduler fairness
test('T27105',
     [when(arch('wasm32'), skip),   # same reason as T367_letnoescape
      fragile(27522),
      all_available_io_managers,
      run_timeout_multiplier(0.05)], # we expect this to run for ~2s
     compile_and_run, [''])
test('T27105_fail',
     [when(arch('wasm32'), skip),
      # And we can expect it to fail if we context switch too coarsely
      extra_run_opts('+RTS -C0.2 -RTS'), expect_fail,
      run_timeout_multiplier(0.05)],
     multimod_compile_and_run, ['T27105.hs', ''])

test('T27657a', normal, compile_and_run, [''])
test('T27657b', all_available_io_managers, compile_and_run, [''])
