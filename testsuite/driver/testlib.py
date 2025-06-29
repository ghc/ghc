# coding=utf8
#
# (c) Simon Marlow 2002
#

import csv
import io
import shutil
import os
import re
import traceback
import time
import datetime
import copy
import glob
import random
import sys
from math import ceil, trunc, floor, log
from pathlib import Path, PurePath
import collections
import collections.abc
import subprocess
import json

from testglobals import config, ghc_env, default_testopts, brokens, t, \
                        TestRun, TestResult, TestOptions, PerfMetric
from testutil import discover_io_managers, strip_quotes, lndir, link_or_copy_file, passed, \
                     failBecause, residency_testing_metrics, \
                     stable_perf_counters, \
                     PassFail, badResult, str_warn, str_removeprefix, \
                     io_manager_test_name_suffix
from term_color import Color, colored_if
import testutil
from cpu_features import have_cpu_feature
import perf_notes as Perf
from perf_notes import MetricChange, PerfStat, StatsException, AlwaysAccept, RelativeMetricAcceptanceWindow

from my_typing import *

from threading import Timer
from collections import OrderedDict

from _elffile import ELFFile

import asyncio
import contextvars

global wantToStop
wantToStop = False

global title_update_timer
title_update_timer = None

# Update terminal title
# useful progress indicator even when make test VERBOSE=1
# Debounce the updates to avoid spamming them.
def update_terminal_title(progress_args):
    global title_update_timer
    if config.supports_colors:
      def worker():
          print("\033]0;{0} {1} of {2} {3}\007".format(*progress_args), end="")
          sys.stdout.flush()
      if title_update_timer:
        title_update_timer.cancel()
      title_update_timer=Timer(0.05,worker)
      title_update_timer.start()

# I have no idea what the type of this is
global thisdir_settings
thisdir_settings = None # type: ignore

def stopNow() -> None:
    global wantToStop
    wantToStop = True

def stopping() -> bool:
    return wantToStop

_all_ways = None

def get_all_ways() -> Set[WayName]:
    global _all_ways
    if _all_ways is None:
        _all_ways = set(config.way_flags.keys())
    return _all_ways

# Options valid for the current test only (these get reset to
# testdir_testopts after each test).

global testopts_ctx_var
testopts_ctx_var = contextvars.ContextVar('testopts_ctx_var') # type: ignore

def getTestOpts() -> TestOptions:
    return testopts_ctx_var.get()

def setLocalTestOpts(opts: TestOptions) -> None:
    global testopts_ctx_var
    testopts_ctx_var.set(opts)

def needsTargetWrapper() -> bool:
    """ Do we need to use a target wrapper? """
    return config.target_wrapper is not None

def isCompilerStatsTest() -> bool:
    opts = getTestOpts()
    return bool(opts.is_compiler_stats_test)

def isGenericStatsTest() -> bool:
    opts = getTestOpts()
    return bool(opts.generic_stats_test)

def isStatsTest() -> bool:
    opts = getTestOpts()
    return opts.is_stats_test

# This can be called at the top of a file of tests, to set default test options
# for the following tests.
def setTestOpts( f ):
    global thisdir_settings
    thisdir_settings = [thisdir_settings, f]

# -----------------------------------------------------------------------------
# Canned setup functions for common cases.  eg. for a test you might say
#
#      test('test001', normal, compile, [''])
#
# to run it without any options, but change it to
#
#      test('test001', expect_fail, compile, [''])
#
# to expect failure for this test.
#
# type TestOpt = (name :: String, opts :: Object) -> IO ()

def normal( name, opts ):
    return;

# A test with no hadrian built dependencies, including the test compiler
# This is used for linters.
def no_deps( name, opts):
    opts.hadrian_deps = set()
    return;

def skip( name, opts ):
    opts.skip = True

# disable test on JS arch
def js_skip( name, opts ):
    if js_arch():
        skip(name,opts)

# disable test on WASM arch
def wasm_skip( name, opts ):
    if wasm_arch():
        skip(name,opts)

def windows_skip(name,opts):
    if on_windows():
        skip(name,opts)

# expect broken for the JS backend
def js_broken( bug: IssueNumber ):
    if js_arch():
        return expect_broken(bug);
    else:
        return normal;

def wasm_broken( bug: IssueNumber ):
    if wasm_arch():
        return expect_broken(bug);
    else:
        return normal;

# expect occasional failures for the JS backend
def js_fragile( bug: IssueNumber ):
    if js_arch():
        return fragile(bug);
    else:
        return normal;

def expect_fail( name, opts ):
    # The compiler, testdriver, OS or platform is missing a certain
    # feature, and we don't plan to or can't fix it now or in the
    # future.
    opts.expect = 'fail';

def no_lint( name, opts ):
   """Disable Core, STG and Cmm lints. Useful when testing compiler perf."""
   opts.compiler_always_flags = \
       [opt for opt in opts.compiler_always_flags \
            if opt not in ['-dcore-lint', '-dstg-lint', '-dcmm-lint']]

def stage1(name, opts):
    # See Note [Why is there no stage1 setup function?]
    framework_fail(name, None,
                   'add your test to testsuite/tests/stage1 instead')

# Note [Why is there no stage1 setup function?]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Presumably a stage1 setup function would signal that the stage1
# compiler should be used to compile a test.
#
# Trouble is, the path to the compiler + the `ghc --info` settings for
# that compiler are currently passed in from the `make` part of the
# testsuite driver.
#
# Switching compilers in the Python part would be entirely too late, as
# all ghc_with_* settings would be wrong. See config/ghc for possible
# consequences (for example, config.run_ways would still be
# based on the default compiler, quite likely causing ./validate --slow
# to fail).
#
# It would be possible to let the Python part of the testsuite driver
# make the call to `ghc --info`, but doing so would require quite some
# work. Care has to be taken to not affect the run_command tests for
# example, as they also use the `ghc --info` settings:
#     quasiquotation/qq007/Makefile:ifeq "$(GhcDynamic)" "YES"
#
# If you want a test to run using the stage1 compiler, add it to the
# testsuite/tests/stage1 directory. Validate runs the tests in that
# directory with `make stage=1`.

def _req_hadrian_deps(name,opts,deps):
    opts.hadrian_deps.update(deps)

def req_hadrian_deps(deps):
    return lambda name, opts: _req_hadrian_deps(name,opts,deps)

# We want the 'docs-haddock' dependency and not just the
# haddock executable since the haddock tests need documentation
# for the boot libraries
def req_haddock( name, opts ):
    _req_hadrian_deps(name,opts,["docs-haddock"])
    if not config.haddock:
        opts.expect = 'missing-lib'
        opts.skip   = True

def req_profiling( name, opts ):
    '''Require the profiling libraries (add 'GhcLibWays += p' to mk/build.mk)'''
    if not config.have_profiling:
        opts.expect = 'fail'

def req_dynamic_lib_support( name, opts ):
    '''
    Require that the platform have shared object support (N.B. this doesn't
    necessary imply that GHC supports the dynamic way).
    '''
    if not config.supports_dynamic_libs:
        opts.expect = 'fail'

def req_dynamic_hs( name, opts ):
    '''
    Require that the GHC supports dynamic linking of Haskell objects on the
    platform
    '''
    if not config.supports_dynamic_hs:
        opts.expect = 'fail'

def req_dynamic_ghc( name, opts ):
    '''
    Require that the GHC is dynamically linked, if static then skip.
    See tests/perf/size/all.T, specifically foo.so tests for use case
    and example
    '''
    if not config.ghc_dynamic:
        skip(name,opts)

def req_interp( name, opts ):
    if not config.have_interp:
        opts.expect = 'fail'

def req_bco( name, opts ):
    '''
    Require support for ByteCode
    '''

    # Requires the interpreter
    req_interp(name, opts)

    # JS backend doesn't support ByteCode
    js_skip(name, opts)

def req_c_rts( name, opts ):
    """ Require the C runtime system (rather than, e.g. the Javascript RTS). """
    js_skip(name, opts)

def req_rts_linker( name, opts ):
    if not config.have_RTS_linker:
        opts.expect = 'fail'
    # JS backend doesn't provide the RTS linker
    js_skip(name, opts)

def req_c( name, opts ):
    """
    Mark a test as requiring C source file support
    """
    # JS backend doesn't support C (yet)
    js_skip(name, opts)

def req_cxx( name, opts ):
    """
    Mark a test as requiring C++ source file support
    """
    # JS backend doesn't support C (yet)
    js_skip(name, opts)

def req_cmm( name, opts ):
    """
    Mark a test as requiring Cmm support
    """
    # JS backend doesn't support Cmm
    js_skip(name, opts)
    omit_ghci(name, opts)

def req_ffi_exports( name, opts):
    """
    Mark a test as requiring FFI exports
    """
    # JS backend doesn't support FFI exports (yet)
    js_skip(name, opts)

def req_asm( name, opts):
    """
    Mark a test as requiring LangAsm support
    """
    # JS backend doesn't support asm
    js_skip(name, opts)

def req_th( name, opts ):
    """
    Mark a test as requiring TemplateHaskell. In addition to having interpreter
    support, currently this means that we don't run the test in the profasm when
    when GHC is dynamically-linked since we can't load profiled objects in this
    case.
    """

    # The JS target always supports TH, even in the stage1 compiler
    # However it doesn't support the "Interpreter" yet (GHCi).
    # So specifically enables TH here for JS.
    if js_arch():
        return normal;

    req_interp(name, opts);

    if ghc_dynamic():
        return _omit_ways(name, opts, [WayName('profasm'), WayName('profthreaded')])

def req_plugins( name, opts ):
    """
    Mark a test as requiring GHC plugins. In additional to having
    interpreter support, currently we don't run the test for cross
    GHCs, since plugin support for cross GHC (!7377) is unfinished
    work (#14335) and completely untested in CI, and we don't enable
    the internal-interpreter flag for the ghc library for cross GHC
    anyway.
    """
    req_interp(name, opts)

    # Plugins aren't supported with the external interpreter (#14335)
    expect_broken_for(IssueNumber(14335),[WayName('ext-interp')])(name,opts)

    if config.cross:
        opts.skip = True

def req_ghc_smp( name, opts ):
    """
    Mark a test as requiring GHC to be linked with an RTS that supports smp.
    """
    if not config.ghc_has_smp:
        opts.skip = True

def req_target_smp( name, opts ):
    """
    Mark a test as requiring smp when run on the target. If the target does
    not support smp, then skip the test. Use this when the
    test needs to run with smp support.
    """
    if not config.target_has_smp:
        opts.skip = True

def req_ghc_with_threaded_rts( name, opts ):
    if not config.ghc_with_threaded_rts:
        opts.skip = True

def req_process( name, opts ):
    if not config.have_process:
        opts.skip = True

def req_host_target_ghc( name, opts ):
    """
    When testing a cross GHC, some test cases require a host GHC as well (e.g.
    for compiling custom Setup.hs). This is not supported yet (#23236), so for
    the time being we skip them when testing cross GHCs. However, for cross targets
    which don't need a target wrapper (e.g. javascript), we can still run these testcases.
    """
    if needsTargetWrapper():
        opts.skip = True

has_ls_files = None

# Check that ls-files works and returns files from the source tree.
# We just check that "hie.yaml" is there because it's top-level (don't have to deal with
# path differences) and quite unique to GHC.
def req_ls_files(name, opts):
    global has_ls_files
    if has_ls_files is None:
        try:
            files = subprocess.check_output(['git', 'ls-files']).splitlines()
            has_ls_files = b"hie.yaml" in files
        except subprocess.CalledProcessError:
            has_ls_files = False

    if not has_ls_files:
        skip(name, opts)

def req_basic_simd_cpu( name, opts ):
    """
    Require basic SIMD support.
    Architectures which support at least 128 bit wide SIMD vectors:
     - X86 with SSE2
     - AArch64 (which includes NEON)
     - RISC-V with vector extension (VLEN >= 128bit)
     - PowerPC with AltiVec (not currently supported)
    """

    if not (arch('aarch64') or have_cpu_feature('sse2') or have_cpu_feature('zvl128b')):
        opts.skip = True

def req_fma_cpu( name, opts ):
    """
    Require FMA support.
    """

    # RISC-V: We imply float and double extensions (rv64g), so we only have to
    # check for vector support.
    # AArch64: Always expect FMA support.
    if not (have_cpu_feature('fma') or arch('aarch64') or have_cpu_feature('zvl128b')):
        opts.skip = True

def ignore_stdout(name, opts):
    opts.ignore_stdout = True

def ignore_stderr(name, opts):
    opts.ignore_stderr = True

def ignore_extension(name, opts):
    """
    Some tests generate files that are not expected to be suffixed with an
    extension type, such as .exe on windows. This option allows these tests to
    have finer-grained control over the filename that the testsuite will look
    for. Examples of such tests are hpc tests which expect a .tix extension and
    hp2ps tests which expect .hp. For these tests, on windows and without
    ignoring the extension, the testsuite will look for, e.g., 'foo.exe.tix'
    instead of 'foo.tix'.
    """
    opts.ignore_extension = True

def combined_output( name, opts ):
    opts.combined_output = True

def dep_makefile( name, opts ):
    """
    For make_depend tests: write the -dep-makefile output and
    compare it against <name>.dep-makefile.
    """
    opts.dep_makefile = DepMode.FILE

def dep_json( name, opts ):
    """
    For make_depend tests: write the -dep-json output and
    compare it against <name>.dep-json.
    """
    opts.dep_json = DepMode.FILE

def dep_makefile_stdout( name, opts ):
    """
    For make_depend tests: add -dep-makefile-stdout flag.
    """
    opts.dep_makefile = DepMode.STDOUT

def dep_json_stdout( name, opts ):
    """
    For make_depend tests: add -dep-json-stdout flag.
    """
    opts.dep_json = DepMode.STDOUT

def ignore_dep_outputs( name, opts ):
    """
    For make_depend tests: still write the outputs requested by 'dep_makefile'
    and 'dep_json', but don't compare them against the expected files.
    Useful for performance tests.
    """
    opts.ignore_dep_outputs = True

def use_specs( specs ):
    """
    use_specs allows one to override files based on suffixes. e.g. 'stdout',
    'stderr', 'asm', 'prof.sample', etc.

    Example use_specs({'stdout' : 'prof002.stdout'}) to make the test re-use
    prof002.stdout.

    Full Example:
    test('T5889', [only_ways(['normal']), req_profiling,
                   extra_files(['T5889/A.hs', 'T5889/B.hs']),
                   use_specs({'stdout' : 'prof002.stdout'})],
         multimod_compile,
         ['A B', '-O -prof -fno-prof-count-entries -v0'])

    """
    assert isinstance(specs, dict)
    return lambda name, opts, s=specs: _use_specs( name, opts, s )

def _use_specs( name, opts, specs ):
    opts.extra_files.extend(specs.values ())
    opts.use_specs = specs

# -----

def _lint_ways(name: TestName, ways: List[WayName]) -> None:
    """ Check that all of the ways in a list are valid. """
    unknown_ways = [way
                    for way in get_all_ways()
                    if way not in get_all_ways()
                    ]
    if len(unknown_ways) > 0:
        framework_fail(name, None, 'Unknown ways: %s' % (unknown_ways,))

def expect_fail_for( ways: List[WayName] ):
    def helper( name: TestName, opts ):
        _lint_ways(name, ways)
        opts.expect_fail_for = ways

    return helper


def expect_broken( bug: IssueNumber ):
    """
    This test is expected not to work due to the indicated issue number.
    """
    def helper( name: TestName, opts ):
        record_broken(name, opts, bug)
        opts.expect = 'fail';

    return helper


def expect_broken_for( bug: IssueNumber, ways: List[WayName] ):
    def helper( name: TestName, opts ):
        _lint_ways(name, ways)
        record_broken(name, opts, bug)
        opts.expect_fail_for = ways

    return helper


def record_broken(name: TestName, opts, bug: IssueNumber):
    me = (bug, opts.testdir, name)
    if not me in brokens:
        brokens.append(me)

def _expect_pass(way):
    # Helper function. Not intended for use in .T files.
    opts = getTestOpts()
    return opts.expect == 'pass' and way not in opts.expect_fail_for

# -----

def fragile( bug: IssueNumber ):
    """
    Indicates that failures of this test should be ignored due to fragility
    documented in the given ticket.
    """
    def helper( name, opts, bug=bug ):
        record_broken(name, opts, bug)
        opts.fragile_ways += config.way_flags.keys()

    return helper

def fragile_for( bug: IssueNumber, ways: List[WayName] ):
    """
    Indicates that failures of this test should be ignored due to fragility in
    the given test ways as documented in the given ticket.
    """
    def helper( name: TestName, opts ):
        _lint_ways(name, ways)
        record_broken(name, opts, bug)
        opts.fragile_ways += ways

    return helper

# -----

def omit_ways( ways: List[WayName] ):
    return lambda name, opts: _omit_ways(name, opts, ways)

def _omit_ways( name: TestName, opts, ways: List[WayName] ):
    _lint_ways(name, ways)
    opts.omit_ways += ways

omit_ghci = omit_ways([WayName('ghci'), WayName('ghci-opt')])

# -----

def only_ways( ways: List[WayName] ):
    def helper( name: TestName, opts ):
        _lint_ways(name, ways)
        opts.only_ways = ways

    return helper

only_ghci = only_ways([WayName('ghci'), WayName('ghci-opt')])

# -----

def valid_way( way: WayName ) -> bool:
    if way in {'ghci', 'ghci-opt'}:
        return config.have_RTS_linker
    if way in {'ghci-ext'}:
        return config.have_ext_interp
    if way in {'ghci-ext-prof'}:
        return config.have_ext_interp and config.have_profiling
    return True

def extra_ways( ways: List[WayName] ):
    def helper( name: TestName, opts ):
        _lint_ways(name, ways)
        opts.extra_ways += [way for way in ways if valid_way(way) and way not in opts.extra_ways]

    return helper

# -----

def _io_managers( name: TestName, opts, io_mgrs: Union[List[str], str] ) -> None:
    if isinstance(io_mgrs, str):
        io_mgrs = [io_mgrs]
    opts.io_managers = io_mgrs

def io_managers( io_mgrs: List[str] ):
    """
    Further split test cases into the given IO Managers if available.
    Available IO Managers are determined by the test case's way (threaded/non-threads) and OS.
    You'll likely want to use `extra_ways(['threaded2'])` if you want to test threaded IO Managers (e.g. mio).
    """
    return lambda name, opts: _io_managers(name, opts, io_mgrs)

def all_available_io_managers( name: TestName, opts ):
    """
    Further split test cases into all available IO Managers.
    Available IO Managers are determined by the test case's way (threaded/non-threads) and OS.
    You'll likely want to use `extra_ways(['threaded2'])` to ensure threaded IO Managers are tested (e.g. mio).
    """
    _io_managers(name, opts, config.io_managers_all)

def all_available_io_managers_except(exclude: Union[List[str], str]):
    """
    Further split test cases into all available (except the given excluded) IO Managers.
    Available IO Managers are determined by the test case's way (threaded/non-threads) and OS.
    You'll likely want to use `extra_ways(['threaded2'])` to ensure threaded IO Managers are tested (e.g. mio).
    """
    if isinstance(exclude, str):
        exclude = [exclude]
    return lambda name, opts: _io_managers(name, opts, list(set(config.io_managers_all) - set(exclude)))

# -----

def set_stdin( file ):
   return lambda name, opts, f=file: _set_stdin(name, opts, f);

def _set_stdin( name, opts, f ):
   opts.stdin = f

# -----

def exit_code( val: int ):
    return lambda name, opts, v=val: _exit_code(name, opts, v);

def _exit_code( name, opts, v ):
    opts.exit_code = v

def signal_exit_code( val: int ):
    if opsys('solaris2'):
        return exit_code( val )
    elif arch('wasm32'):
        # wasmtime always exits with 1 when wasm program exits with a
        # non-zero exit code
        return exit_code(1)
    else:
        # When application running on Linux receives fatal error
        # signal, then its exit code is encoded as 128 + signal
        # value. See http://www.tldp.org/LDP/abs/html/exitcodes.html
        # I assume that Mac OS X behaves in the same way at least Mac
        # OS X builder behavior suggests this.
        return exit_code( val+128 )

# -----

def pre_cmd_timeout_multiplier( val: float ):
    return lambda name, opts, v=val: _pre_cmd_timeout_multiplier(name, opts, v)

def _pre_cmd_timeout_multiplier( name, opts, v ):
    opts.pre_cmd_timeout_multiplier = v

def compile_timeout_multiplier( val: float ):
    return lambda name, opts, v=val: _compile_timeout_multiplier(name, opts, v)

def _compile_timeout_multiplier( name, opts, v ):
    opts.compile_timeout_multiplier = v

def run_timeout_multiplier( val: float ):
    return lambda name, opts, v=val: _run_timeout_multiplier(name, opts, v)

def _run_timeout_multiplier( name, opts, v ):
    opts.run_timeout_multiplier = v

# -----

def extra_run_opts( val ):
    return lambda name, opts, v=val: _extra_run_opts(name, opts, v);

def _extra_run_opts( name, opts, v ):
    opts.extra_run_opts += " " + v

# -----

def extra_hc_opts( val ):
    return lambda name, opts, v=val: _extra_hc_opts(name, opts, v);

def _extra_hc_opts( name, opts, v ):
    opts.extra_hc_opts += " " + v

# -----

def extra_clean( files ):
    # TODO. Remove all calls to extra_clean.
    return lambda _name, _opts: None

def extra_files(files):
    return lambda name, opts: _extra_files(name, opts, files)

def _extra_files(name, opts, files):
    opts.extra_files.extend(files)

def mini_quickcheck(name, opts):
    miniqc = os.path.relpath(config.top / 'tests' / 'MiniQuickCheck.hs', opts.srcdir)
    opts.extra_files.extend([miniqc])
    opts.extra_run_opts += ' ' + str(random.getrandbits(64))

# Record the size of a specific file
def collect_size ( deviation, path ):
    return collect_size_func(deviation, lambda: path)

def collect_size_func ( deviation, path_func ):
    return collect_generic_stat ( 'size', deviation, lambda way: os.path.getsize(in_testdir(path_func())) )

def get_dir_size(path) -> int:
    total = 0
    with os.scandir(path) as it:
        for entry in it:
            if entry.is_file():
                total += entry.stat().st_size
            elif entry.is_dir():
                total += get_dir_size(entry.path)
    return total

def collect_size_dir ( deviation, path ):
    return collect_size_dir_func ( deviation, lambda: path )

# Like collect_size_dir but the path is passed as a function which can be evaluated later.
def collect_size_dir_func( deviation, path_func ):
    return collect_generic_stat ( 'size', deviation, lambda way: get_dir_size(path_func()) )

# Read a number from a specific file
def stat_from_file ( metric, deviation, path ):
    def read_file (way):
        with open(in_testdir(path)) as f:
            return int(f.read())
    return collect_generic_stat ( metric, deviation, read_file )


# Define a set of generic stat tests
def collect_generic_stats ( metric_info ):
    def f(name, opts, f=metric_info):
        return _collect_generic_stat(name, opts, metric_info)
    return f

# wrap the call to collect_size_dir with path_from_ghcPkg in a function. Python
# is call-by-value so if we placed the call in an all.T file then the python
# interpreter would evaluate the call to path_from_ghcPkg
def collect_size_ghc_pkg (deviation, library):
    return collect_size_dir_func(deviation, lambda: path_from_ghcPkg(library, "library-dirs"))

# same for collect_size and find_so
def collect_object_size (deviation, library, use_non_inplace=False):
    if use_non_inplace:
        return collect_size_func(deviation, lambda: find_non_inplace_so(library))
    else:
        return collect_size_func(deviation, lambda: find_so(library))

def path_from_ghcPkg (library, field):
    """Find the field as a path for a library via a call to ghc-pkg. This is a
    testsuite wrapper around a call to ghc-pkg field {library} {field}.
    """

    ### example output from ghc-pkg:
    ###  $ ./ghc-pkg field Cabal library-dirs
    ###    library-dirs: /home/doyougnu/programming/haskell/ghc/_build/stage1/lib/../lib/x86_64-linux-ghc-9.11.20240424/Cabal-3.11.0.0-inplace
    ###    so we split the string and drop the 'library-dirs'
    ghcPkgCmd = fr"{config.ghc_pkg} field {library} {field}"

    try:
        result = subprocess.run(ghcPkgCmd, capture_output=True, shell=True)

        # check_returncode throws an exception if the return code is not 0.
        result.check_returncode()

        # if we get here then the call worked and we have the path we split by
        # whitespace and then return the path which becomes the second element
        # in the array
        return re.split(r'\s+', result.stdout.decode("utf-8"))[1]
    except Exception as e:
        message = f"""
        Attempt to find {field} of {library} using ghc-pkg failed.
        ghc-pkg path: {config.ghc_pkg}
        error" {e}
        """
        print(message)


def _find_so(lib, directory, in_place):
    """Find a shared object file (.so) for lib in directory. We deliberately
    keep the regex simple, just removing the ghc version and project version.
    Example:

    _find_so("Cabal-syntax-3.11.0.0", path-from-ghc-pkg, True) ==>
    /builds/ghc/ghc/_build/install/lib/ghc-9.11.20240410/lib/x86_64-linux-ghc-9.11.20240410/libHSCabal-syntax-3.11.0.0-inplace-ghc9.11.20240410.so

    For a release build the filename replaces "inplace" for a hash (765d in
    this case): libHSCabal-3.12.0.0-765d-ghc9.11.20240508.so
    """

    # produce the suffix for the CI operating system
    suffix = "so"
    # config.os is host os
    if not config.cross:
        if config.os == "mingw32":
            suffix = "dll"
        elif config.os == "darwin":
            suffix = "dylib"

    # Most artfacts are of the form foo-inplace, or foo-<hash> for release
    # builds, except for the rts.
    # "\d+(\.\d+)+" matches version numbers, such as 3.12.0.0 in the above example
    # "\w+"         matches the hash on release builds or "inplace", such as 765d in the example
    # "ghc\S+"      matches the ghc build name: ghc9.11.20240508
    if in_place:
        to_match = r'libHS{}-\d+(\.\d+)+-[a-z0-9]+-ghc\S+\.' + suffix
    else:
        to_match = r'libHS{}-\d+(\.\d+)+-ghc\S+\.' + suffix

    matches = []
    # wrap this in some exception handling, hadrian test will error out because
    # these files don't exist yet, so we pass when this occurs
    try:
        for f in os.listdir(directory):
            if f.endswith(suffix):
                pattern = re.compile(to_match.format(re.escape(lib)))
                match   = re.match(pattern, f)
                if match:
                    matches.append(match.group())
        return os.path.join(directory, matches[0])
    except:
        failBecause('Could not find shared object file: ' + lib)

def find_so(lib):
    return _find_so(lib,path_from_ghcPkg(lib, "dynamic-library-dirs"),True)

def find_non_inplace_so(lib):
    return _find_so(lib,path_from_ghcPkg(lib, "dynamic-library-dirs"),False)


def collect_generic_stat ( metric, deviation: Optional[int], get_stat: Callable[[WayName], Any]):
    """
    Define a generic stat test, which computes the statistic by calling the function
    given as the third argument.

    If no deviation is given, the test cannot fail, but the metric will be recorded nevertheless.
    """
    return collect_generic_stats ( { metric: { 'deviation': deviation, 'current': get_stat } } )

def _collect_generic_stat(name : TestName, opts, metric_infos):


    # Add new stats to the stat list
    opts.generic_stats_test.update(metric_infos)

    # Add the way to determine the baseline
    for (metric, info) in metric_infos.items():
        def baselineByWay(way, target_commit, metric=metric):
            return Perf.baseline_metric( \
                              target_commit, name, config.test_env, metric, way, \
                              config.baseline_commit )
        opts.generic_stats_test[metric]["baseline"] = baselineByWay


# -----

# metric is either a single metric name or a set of metric names. Use one
# call per metric so each gets a tolerance matched to its noise profile.
# See Note [Measuring residency] for the residency metrics.
#
# collect_compiler_stats is used when the metrics collected are about the compiler.
# collect_stats is used in the majority case when the metrics to be collected
# are about the performance of the runtime code generated by the compiler.
def collect_compiler_stats(metric, deviation):
    def f(name, opts, m=metric, d=deviation):
        no_lint(name, opts)
        return _collect_stats(name, opts, m, d, None, True)
    return f

def collect_stats(metric, deviation, static_stats_file=None):
    return lambda name, opts, m=metric, d=deviation, s=static_stats_file: _collect_stats(name, opts, m, d, s)

def statsFile(comp_test: bool, name: str) -> str:
    return name + ('.comp' if comp_test else '') + '.stats'

def perfStatsFile(comp_test: bool, name: str) -> str:
    return name + ('.comp' if comp_test else '') + '.perf.csv'

# This is an internal function that is used only in the implementation.
# 'is_compiler_stats_test' is somewhat of an unfortunate name.
# If the boolean is set to true, it indicates that this test is one that
# measures the performance numbers of the compiler.
# As this is a fairly rare case in the testsuite, it defaults to false to
# indicate that it is a 'normal' performance test.
def _collect_stats(name: TestName, opts, metrics, deviation: Optional[int],
                    static_stats_file: Optional[Union[Path,str]],
                    is_compiler_stats_test: bool = False, is_compiler_perf_test: bool = False) -> None:
    if not re.match('^[0-9]*[a-zA-Z][a-zA-Z0-9._-]*$', name):
        failBecause('This test has an invalid name.')

    if is_compiler_perf_test and config.perf_path is None:
        # If we are doing a 'perf' run but no 'perf' is configured,
        # don't try to read the results.
        # This is a bit weird, though.
        return

    # Normalize metrics to a set of strings.
    if isinstance(metrics, str):
        metrics = { metrics }

    opts.is_stats_test = True
    if is_compiler_stats_test:
        opts.is_compiler_stats_test = True
        tag = 'compile_time'
    else:
        tag = 'runtime'

    # Performance numbers change when debugging is on, making the results
    # useless and confusing. This applies to runtime numbers too, since
    # debugged flavours also build the boot libraries without optimisation.
    # Therefore, skip if debugging is on.
    if config.compiler_debugged:
        opts.skip = True

    # If there are any residency testing metrics then turn on RESIDENCY_OPTS
    if residency_testing_metrics() & metrics:
        if is_compiler_stats_test:
            _extra_hc_opts(name, opts, RESIDENCY_OPTS)
        else:
            _extra_run_opts(name, opts, RESIDENCY_OPTS)

    # How to read the result of the performance test
    def read_stats_file(way, metric_name):
        # Confusingly compile time ghci tests are actually runtime tests, so we have
        # to go and look for the name.stats file rather than name.comp.stats file.
        compiler_stats_test = is_compiler_stats_test and not (way == "ghci" or way == "ghci-opt")

        if static_stats_file:
            stats_file = in_statsdir(static_stats_file)
        else:
            stats_file = Path(in_testdir(statsFile(compiler_stats_test, name)))


        try:
            stats_file_contents = stats_file.read_text()
        except IOError as e:
            raise StatsException(str(e))
        field_match = re.search('\\("' + metric_name + '", "([0-9]+)"\\)', stats_file_contents)
        if field_match is None:
            print('Failed to find metric: ', metric_name)
            raise StatsException("No such metric")
        else:
            val = field_match.group(1)
            assert val is not None
            return int(val)

    # How to read the result of the performance test
    def read_perf_stats_file(way, metric_name):
        FIELDS = ['value','unit','event','runtime','percent']
        # Confusingly compile time ghci tests are actually runtime tests, so we have
        # to go and look for the name.stats file rather than name.comp.stats file.
        compiler_stats_test = is_compiler_stats_test and not (way == "ghci" or way == "ghci-opt")

        perf_stats_file = Path(in_testdir(perfStatsFile(compiler_stats_test, name)))
        perf_metrics = {}
        try:
            perf_csv_lines = perf_stats_file.read_text().splitlines()
            # Output looks like:
            # """
            # # Started on <date>
            #
            # <value>,<unit>,<event>,<runtime>,<percent>,...
            # """
            #
            # Ignore empty lines and lines starting with '#'
            perf_csv = [l for l in perf_csv_lines if l and not l.startswith('#')]

            perf_stats_csv_reader = csv.DictReader(perf_csv, fieldnames=FIELDS, delimiter=";", quotechar="\"")
            for fields in perf_stats_csv_reader:
                perf_metrics[fields['event']] = float(fields['value'])

        except IOError as e:
            raise StatsException(str(e))

        val = perf_metrics[metric_name]
        if val is None:
            print('Failed to find metric: ', metric_name)
            raise StatsException("No such metric")
        else:
            assert val is not None
            return int(val)

    collect_stat = {}
    for metric_name in metrics:
        def action_generator(mn):
            read_stats = read_perf_stats_file if is_compiler_perf_test else read_stats_file
            return lambda way: read_stats(way, mn)
        metric = '{}/{}'.format(tag, metric_name)
        collect_stat[metric] = { "deviation": deviation
                                , "current": action_generator(metric_name) }

    _collect_generic_stat(name, opts, collect_stat)

# -----

def when(b: bool, f):
    # When list_brokens is on, we want to see all expect_broken calls,
    # so we always do f
    if b or config.list_broken:
        return f
    else:
        return normal

def unless(b: bool, f):
    return when(not b, f)

def doing_ghci() -> bool:
    return 'ghci' in config.run_ways or 'ghci-opt' in config.run_ways

def ghc_dynamic() -> bool:
    return config.ghc_dynamic

# Symbols have a leading underscore
def leading_underscore() -> bool:
    return config.leading_underscore

# TNTC enabled
def tables_next_to_code() -> bool:
    return config.tables_next_to_code

def fast() -> bool:
    return config.speed == 2

def slow() -> bool:
    return config.speed == 0

def platform( plat: str ) -> bool:
    return config.platform == plat

KNOWN_OPERATING_SYSTEMS = set([
    'mingw32',
    'freebsd',
    'openbsd',
    'aix',
    'linux',
    'darwin',
    'solaris2',
])

def exe_extension() -> str:
    if wasm_arch():
        return '.wasm'
    elif on_windows():
        return '.exe'
    return ''

def opsys( os: str ) -> bool:
    assert os in KNOWN_OPERATING_SYSTEMS
    return config.os == os

def arch( arch: str ) -> bool:
    return config.arch == arch

def wordsize( ws: int ) -> bool:
    return config.wordsize == str(ws)

def msys( ) -> bool:
    return config.msys

def js_arch() -> bool:
    return arch("javascript");

def on_windows() -> bool:
    return config.os == "mingw32"

def wasm_arch() -> bool:
    return arch("wasm32")

def have_vanilla( ) -> bool:
    return config.have_vanilla

def have_ncg( ) -> bool:
    return config.have_ncg

def have_llvm( ) -> bool:
    return config.have_llvm

def have_dynamic( ) -> bool:
    ''' Were libraries built in the dynamic way? '''
    return config.have_dynamic

def have_fully_static_linking( ) -> bool:
    return is_musl()

def is_musl( ) -> bool:
    ''' Whether we're on a musl system '''
    if config.is_musl is None:
        try:
            with open(sys.executable, "rb") as f:
                ld = ELFFile(f).interpreter
        except (OSError, TypeError, ValueError):
            config.is_musl = False
        else:
            if ld is None or "musl" not in ld:
                config.is_musl = False
            else:
                config.is_musl = True
    return config.is_musl

def have_dynamic_prof( ) -> bool:
    ''' Were libraries built in the profiled dynamic way? '''
    return config.have_profiling_dynamic

''' Were libraries built in the profiled way? '''
def have_profiling( ) -> bool:
    return config.have_profiling

def have_smp() -> bool:
    return config.ghc_has_smp

def have_threaded( ) -> bool:
    return config.ghc_with_threaded_rts

def ghc_with_ipe( ) -> bool:
    return config.ghc_with_ipe

def in_tree_compiler( ) -> bool:
    return config.in_tree_compiler

def unregisterised( ) -> bool:
    return config.unregisterised

def compiler_profiled( ) -> bool:
    return config.compiler_profiled

def compiler_debugged( ) -> bool:
    return config.compiler_debugged

def debug_rts( ) -> bool:
    return config.debug_rts

def have_gdb( ) -> bool:
    return config.have_gdb

def have_ldd( ) -> bool:
    return config.have_ldd

def have_readelf( ) -> bool:
    return config.have_readelf

def have_fast_bignum( ) -> bool:
    return config.have_fast_bignum

def have_slow_bignum( ) -> bool:
    return not(have_fast_bignum())

def llvm_build ( ) -> bool:
    return config.ghc_built_by_llvm

def have_thread_sanitizer( ) -> bool:
    return config.have_thread_sanitizer

def have_ubsan( ) -> bool:
    return config.have_ubsan

def gcc_as_cmmp() -> bool:
    return config.cmm_cpp_is_gcc

# -----

def collect_compiler_perf(deviation: Optional[int] = None):
    """
    Record stable performance counters using `perf stat` when available.
    """
    return [
        _collect_compiler_perf_counters(stable_perf_counters(), deviation)
    ]

def collect_compiler_perf_counters(counters: List[str], deviation: Optional[int] = None):
    """
    Record the given event counters using `perf stat` when available.
    """
    return [
        _collect_compiler_perf_counters(set(counters), deviation)
    ]

def _collect_compiler_perf_counters(counters: Set[str], deviation: Optional[int] = None):
    def f(name, opts):
        # Slightly hacky, we need the requested perf_counters in 'simple_run'.
        # Thus, we have to globally register these counters
        opts.compiler_perf_counters += list(counters)
        _collect_stats(name, opts, counters, deviation, None, True, True)
    return f


# Note [Measuring residency]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~
#
# Residency (peak_megabytes_allocated and max_bytes_used) is sensitive
# to when the major GC runs, which makes it inherently inaccurate.
# Sometime an innocuous change somewhere can shift things around such
# that the samples occur at a different time, and the residency
# appears to change (up or down) when the underlying profile hasn't
# really changed. To further minimize this effect we run with a single
# generation (meaning we get a residency sample on every GC) with a small
# allocation area (as suggested in #17387). That's what +RTS -hT -i0 will do.
# If you find that a test is flaky, sampling frequency can be adjusted by
# shrinking the allocation area (+RTS -A64k, for example).
#
# However, please don't just ignore changes in residency.  If you see
# a change in one of these figures, please check whether it is real or
# not as follows:
#
#  * Run the test with old and new compilers, adding +RTS -hT -i0.001
#    (you don't need to compile anything for profiling or enable profiling
#    libraries to get a heap profile).
#  * view the heap profiles, read off the maximum residency.  If it has
#    really changed, then you know there's an issue.
#
# As an example how much of a difference passing these flags make, here's
# an excerpt from CI metrics from the i386 job of !5604. Note that patch
# only passes RESIDENCY_OPTS to a couple more tests, which to be greatly
# affected:
#
#            Test   Metric         value     New value Change
# ----------------------------------------------------------------
#  T11545(normal) ghc/peak          68.2          56.0 -17.9% GOOD
#  T15304(normal) ghc/peak          40.0          42.0  +5.0%
#  T15630(normal) ghc/peak          16.0          15.0  -6.2%
#  T15304(normal) ghc/max     14177634.7    16174668.0 +14.1% BAD
#  T15630(normal) ghc/max      4583039.1     5457248.0 +19.1%

RESIDENCY_OPTS = '+RTS -A256k -i0 -hT -RTS'

# See Note [Measuring residency].
def collect_runtime_residency(tolerance_pct: float):
    return [
        collect_stats(residency_testing_metrics(), tolerance_pct),
    ]

# See Note [Measuring residency].
def collect_compiler_residency(tolerance_pct: float):
    return [
        collect_compiler_stats(residency_testing_metrics(), tolerance_pct)
    ]

def collect_compiler_runtime(tolerance_pct: float):
    return [
        collect_compiler_stats('bytes allocated', tolerance_pct),
        _collect_compiler_perf_counters(stable_perf_counters())
    ]

# ---

def high_memory_usage(name, opts):
    opts.alone = True

    # ThreadSanitizer significantly increases memory footprint; skip
    if have_thread_sanitizer():
        opts.skip = True

# If a test is for a multi-CPU race, then running the test alone
# increases the chance that we'll actually see it.
def multi_cpu_race(name, opts):
    opts.alone = True

# ---
def literate( name, opts ):
    opts.literate = True

def c_src( name, opts ):
    opts.c_src = True
    req_c (name, opts)

def cxx_src( name, opts ):
    opts.cxx_src = True
    req_cxx (name, opts)

def objc_src( name, opts ):
    opts.objc_src = True

def objcxx_src( name, opts ):
    opts.objcxx_src = True

def cmm_src( name, opts ):
    opts.cmm_src = True
    req_cmm(name, opts)

def outputdir( odir ):
    return lambda name, opts, d=odir: _outputdir(name, opts, d)

def _outputdir( name, opts, odir ):
    opts.outputdir = odir;

# ----

def copy_files(name, opts):
    opts.copy_files = True

# ----

def pre_cmd( cmd ):
    return lambda name, opts, c=cmd: _pre_cmd(name, opts, cmd)

def _pre_cmd( name, opts, cmd ):
    opts.pre_cmd = cmd

# ----

def cmd_prefix( prefix ):
    return lambda name, opts, p=prefix: _cmd_prefix(name, opts, prefix)

def _cmd_prefix( name, opts, prefix ):
    opts.cmd_wrapper = lambda cmd, p=prefix: p + ' ' + cmd;

# ----

def cmd_wrapper( fun ):
    return lambda name, opts, f=fun: _cmd_wrapper(name, opts, fun)

def _cmd_wrapper( name, opts, fun ):
    opts.cmd_wrapper = fun

# ----

def compile_cmd_prefix( prefix ):
    return lambda name, opts, p=prefix: _compile_cmd_prefix(name, opts, prefix)

def _compile_cmd_prefix( name, opts, prefix ):
    opts.compile_cmd_prefix = prefix

# ----

def check_stdout( f ):
    return lambda name, opts, f=f: _check_stdout(name, opts, f)

def _check_stdout( name, opts, f ):
    opts.check_stdout = f

def no_check_hp(name, opts):
    opts.check_hp = False

# ----

def grep_prof ( needle : str, groups = None ):
    return normalise_prof_fun(grep_errmsg_norm(needle, groups))


def normalise_prof_fun ( *fs):
    return lambda name, opts: _normalise_prof_fun(name, opts, fs)

def _normalise_prof_fun ( name, opts, *fs):
    opts.extra_prof_normaliser = join_normalisers(opts.extra_prof_normaliser, fs)


def filter_stdout_lines( regex ):
    """ Filter lines of stdout with the given regular expression """
    def f( name, opts ):
        _normalise_fun(name, opts, lambda s: '\n'.join(re.findall(regex, s)))
    return f

def normalise_slashes( name, opts ):
    _normalise_fun(name, opts, normalise_slashes_)

def normalise_exe( name, opts ):
    _normalise_fun(name, opts, normalise_exe_)

def normalise_fun( *fs ):
    return lambda name, opts: _normalise_fun(name, opts, fs)

def _normalise_fun( name, opts, *fs ):
    opts.extra_normaliser = join_normalisers(opts.extra_normaliser, fs)

def normalise_errmsg_fun( *fs ):
    return lambda name, opts: _normalise_errmsg_fun(name, opts, fs)

def _normalise_errmsg_fun( name, opts, *fs ):
    opts.extra_errmsg_normaliser =  join_normalisers(opts.extra_errmsg_normaliser, fs)

def check_errmsg(needle):
    def norm(str):
        if needle in str:
            return "%s contained in -ddump-simpl\n" % needle
        else:
            return "%s not contained in -ddump-simpl\n" % needle
    return normalise_errmsg_fun(norm)

# grep_errmsg(regex,[groups])
# If groups are given, return only the matched groups
# that matches the regex.
def grep_errmsg_norm(needle:str, groups_may = None):

    def norm(string) -> str:
        if groups_may == None:
            return "".join( filter(lambda l: re.search(needle,l),
                                   string.splitlines(True)))
        else:
            groups = groups_may
            def get_match(string: str):
                m = re.search(needle, string)
                if m:
                    return "".join([m.group(g) for g in groups if m.group(g) is not None])
                else:
                    return None

            matches = [get_match(x) for x in string.splitlines(True)]
            res = "\n".join([x for x in matches if x])
            return res
    return norm

def grep_errmsg(needle: str, groups = None):
    return normalise_errmsg_fun(grep_errmsg_norm(needle, groups))

def multiline_grep_errmsg(needle):
    def norm(s):
        match = re.search(needle, s)
        return "" if match is None else match.group(0)
    return normalise_errmsg_fun(norm)

# The result of -ddump-deriv may contain INLINE pragmas depending on optimization flags.
# We want to strip them off.
normalise_ddump_deriv = grep_errmsg(r"^(?!\s*{-# INLINE)")

def limit_stdout_lines(count):
    return normalise_fun(lambda str: "".join(str.splitlines(True)[:count]))

def normalise_whitespace_fun(f):
    return lambda name, opts: _normalise_whitespace_fun(name, opts, f)

def _normalise_whitespace_fun(name, opts, f):
    opts.whitespace_normaliser = f

def normalise_win32_io_errors(name, opts):
    """
    On Windows we currently have two IO manager implementations: both WinIO IO
    manager and the old POSIX-emulated implementation. These currently differ
    slightly in the error messages that they provide. Normalise these
    differences away, preferring the new WinIO errors.

    This normalization can be dropped when the old IO manager is removed.
    """

    SUBS = [
        ('Bad file descriptor', 'The handle is invalid.'),
        ('Permission denied', 'Access is denied.'),
        ('No such file or directory', 'The system cannot find the file specified.'),
    ]

    def normalizer(s: str) -> str:
        for old,new in SUBS:
            s = s.replace(old, new)

        return s

    if opsys('mingw32'):
        _normalise_fun(name, opts, normalizer)
        _normalise_errmsg_fun(name, opts, normalizer)

def normalise_version_( *pkgs ):
    def normalise_version__( str ):
        # (name)(-version)(-hash)(-components)
        return re.sub('(' + '|'.join(map(re.escape,pkgs)) + r')-[0-9.]+(-[0-9a-zA-Z+]+)?(-[0-9a-zA-Z]+)?',
                      r'\1-<VERSION>-<HASH>', str)
    return normalise_version__

def normalise_version( *pkgs ):
    def normalise_version__( name, opts ):
        _normalise_fun(name, opts, normalise_version_(*pkgs))
        _normalise_errmsg_fun(name, opts, normalise_version_(*pkgs))
    return normalise_version__

def normalise_drive_letter(name, opts):
    # Windows only. Change D:\\ to C:\\.
    _normalise_fun(name, opts, lambda str: re.sub(r'[A-Z]:\\', r'C:\\', str))

def keep_prof_callstacks(name, opts):
    """Keep profiling callstacks.

    Use together with `only_ways(prof_ways)`.
    """
    opts.keep_prof_callstacks = True

def join_normalisers(*a):
    """
    Compose functions, flattening sequences.

       join_normalisers(f1,[f2,f3],f4)

    is the same as

       lambda x: f1(f2(f3(f4(x))))
    """

    def flatten(l):
        """
        Taken from http://stackoverflow.com/a/2158532/946226
        """
        for el in l:
            if (isinstance(el, collections.abc.Iterable)
                and not isinstance(el, (bytes, str))):
                for sub in flatten(el):
                    yield sub
            else:
                yield el

    a = flatten(a)

    fn = lambda x:x # identity function
    for f in a:
        assert callable(f)
        fn = lambda x,f=f,fn=fn: fn(f(x))
    return fn

# ----
# Function for composing two opt-fns together

def executeSetups(fs, name, opts):
    if type(fs) is list:
        # If we have a list of setups, then execute each one
        for f in fs:
            executeSetups(f, name, opts)
    else:
        # fs is a single function, so just apply it
        fs(name, opts)

# -----------------------------------------------------------------------------
# The current directory of tests

def newTestDir(tempdir, dir):

    global thisdir_settings
    # reset the options for this test directory
    def settings(name, opts, tempdir=tempdir, dir=dir):
        return _newTestDir(name, opts, tempdir, dir)
    thisdir_settings = settings

# Should be equal to entry in toplevel .gitignore.
testdir_suffix = '.run'

def _newTestDir(name: TestName, opts: TestOptions, tempdir, dir):
    testdir = os.path.join('', *(p for p in PurePath(dir).parts if p != '..'))
    opts.srcdir = Path.cwd() / dir
    opts.testdir_raw = Path(os.path.join(tempdir, testdir, name + testdir_suffix))
    opts.compiler_always_flags = config.compiler_always_flags

def _result_directory(opts: TestOptions) -> str:
    # The test's source directory, relative to the GHC source root, so it reads
    # the same regardless of which directory `make` was invoked from.
    srcdir = opts.srcdir
    if srcdir is None:
        return ''
    try:
        return os.path.relpath(srcdir, config.top.parent)
    except ValueError:
        # No relative path exists (e.g. different Windows drives); the
        # absolute path is still more useful than nothing.
        return str(srcdir)

# -----------------------------------------------------------------------------
# Actually doing tests

parallelTests = []
aloneTests = []
allTestNames = set([])  # type: Set[TestName]

async def runTest(sem, opts, name: TestName, func, args):
    if sem is None:
        return await test_common_work(name, opts, func, args)
    async with sem:
        return await test_common_work(name, opts, func, args)

# name  :: String
# setup :: [TestOpt] -> IO ()
def test(name: TestName,
         setup: "Callable[[List[TestOptions]], None]",
         func, args) -> None:
    global aloneTests
    global parallelTests
    global allTestNames
    global thisdir_settings
    if name in allTestNames:
        framework_fail(name, None, 'There are multiple tests with this name')
    if not re.match('^[0-9]*[a-zA-Z][a-zA-Z0-9._-]*$', name):
        framework_fail(name, None, 'This test has an invalid name')

    if config.run_only_some_tests:
        if name not in config.only:
            return
        else:
            # Note [Mutating config.only]
            # ~~~~~~~~~~~~~~~~~~~~~~~~~~~
            # config.only is initially the set of tests requested by
            # the user (via 'make TEST='). We then remove all tests that
            # we've already seen (in .T files), so that we can later
            # report on any tests we couldn't find and error out.
            config.only.remove(name)

    if name in config.skip:
        return

    # Make a deep copy of the default_testopts, as we need our own copy
    # of any dictionaries etc inside it. Otherwise, if one test modifies
    # them, all tests will see the modified version!
    myTestOpts = copy.deepcopy(default_testopts)

    executeSetups([thisdir_settings, setup], name, myTestOpts)

    if name in config.broken_tests:
        myTestOpts.expect = 'fail'

    thisTest = lambda sem: runTest(sem, myTestOpts, name, func, args)
    if myTestOpts.alone:
        aloneTests.append(thisTest)
    else:
        parallelTests.append(thisTest)
    allTestNames.add(name)

def get_package_cache_timestamp() -> float:
    if config.package_conf_cache_file is None:
        return 0.0
    else:
        try:
            return config.package_conf_cache_file.stat().st_mtime
        except:
            return 0.0

do_not_copy = ('.hi', '.o', '.dyn_hi'
              , '.dyn_o', '.out'
              ,'.hi-boot', '.o-boot') # 12112

def way_supports_io_manager(way: WayName, io_manager: Optional[str]) -> bool:
    # All ways support a default IO Manager
    if io_manager is None:
        return True

    way_is_threaded = '-threaded' in config.way_flags[way]
    available_io_managers = config.io_managers_threaded if way_is_threaded else config.io_managers_nonthreaded
    return io_manager in available_io_managers

async def test_common_work(name: TestName, opts,
                     func, args) -> None:
    try:
        t.total_tests += 1
        setLocalTestOpts(opts)

        package_conf_cache_file_start_timestamp = get_package_cache_timestamp()

        # All the ways we might run this test
        if func == compile or func == multimod_compile:
            all_ways = config.compile_ways
        elif func in [compile_and_run, multi_compile_and_run, multimod_compile_and_run]:
            all_ways = config.run_ways
        elif func == ghci_script or func == ghci_multiunit_script:
            if config.have_interp:
                all_ways = [WayName('ghci'), WayName('ghci-opt')]
            else:
                all_ways = []
            if needsTargetWrapper():
                opts.skip = True
        elif func in [makefile_test, run_command]:
            # Note [Makefile tests are supposed to be run in all ways]
            # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
            # Makefile tests aren't necessarily runtime or compile-time
            # specific. Assume we can run them in all ways. See #16042 for what
            # happened previously.
            #
            # For example, the WASM test environment requires a target wrapper to run tests
            # which is why Makefile tests are skipped by default. For cases where the
            # target wrapper is actually not needed we can trigger Makefile tests to run
            # by using something like `pre_cmd('$MAKE -s --no-print-directory...`.
            # Examples of this can be found throughout the code.
            #
            # Additionally, it is useful to set `multimod_compile` as the running mode
            # because it provides enough flexibility to specify source names to compile
            # without wasting time on running.
            #
            # `ignore_stdout` and `ignore_stderr` could also be helpful in cases where
            # all you need is to compare the exit code with 0.
            all_ways = config.compile_ways + config.run_ways
            if needsTargetWrapper():
                opts.skip = True
        else:
            all_ways = [WayName('normal')]

        # A test itself can request extra ways by setting opts.extra_ways
        all_ways = list(OrderedDict.fromkeys(all_ways + [way for way in opts.extra_ways if way not in all_ways]))

        # We split each way over available io managers
        if len(opts.io_managers) == 0:
            framework_fail(name, None, 'opts.io_managers is empty')
        all_ways_and_io_managers = dict(
            (
                way,
                [io_manager
                    for io_manager in opts.io_managers
                    if way_supports_io_manager(way, io_manager)
                ]
            )
            for way in all_ways
        )

        for io_managers in all_ways_and_io_managers.values():
            t.total_test_cases += len(io_managers)

        only_ways = getTestOpts().only_ways
        ok_way = lambda way: \
            not getTestOpts().skip \
            and (only_ways is None
                 or (only_ways is not None and way in only_ways)) \
            and (config.cmdline_ways == [] or way in config.cmdline_ways) \
            and (not (config.skip_perf_tests and isStatsTest())) \
            and (not (config.only_perf_tests and not isStatsTest())) \
            and way not in getTestOpts().omit_ways

        # Which ways we are asked to skip
        do_ways = list(filter (ok_way,all_ways))

        if config.accept:
            # For --accept, run the normal way and in each way that has a
            # way-specific expected output file (e.g. T20696.stderr-ext-interp).
            def has_way_specific_output(way: WayName) -> bool:
                for ext in ['stdout', 'stderr']:
                    path = in_srcdir(name + '.' + ext + '-' + way)
                    if path.exists():
                        return True
                return False
            way_specific_ways = list(filter(has_way_specific_output, do_ways))
            do_ways = do_ways[:1] + [w for w in way_specific_ways if w not in do_ways[:1]]

        # If speed=SLOW, we run all ways.
        # If speed=NORMAL or FAST and at least one command-line way is given,
        # we run all the command-line ways.
        elif config.cmdline_ways:
            pass

        # Otherwise, we trim it down to:
        #  - a single default way (typically 'normal')
        #  - and, additionally, the test's extra ways.
        elif config.speed > 0:
            explicit_ways = list(filter(lambda way: way in opts.extra_ways, do_ways))
            other_ways = list(filter(lambda way: way not in opts.extra_ways, do_ways))
            do_ways = other_ways[:1] + explicit_ways

        # Find all files in the source directory that this test
        # depends on. Do this only once for all ways.
        # Generously add all filenames that start with the name of
        # the test to this set, as a convenience to test authors.
        # They will have to use the `extra_files` setup function to
        # specify all other files that their test depends on (but
        # this seems to be necessary for only about 10% of all
        # tests).
        files = set(f for f in os.listdir(str(opts.srcdir))
                       if f.startswith(name) and not f == name and
                          not f.endswith(testdir_suffix) and
                          not os.path.splitext(f)[1] in do_not_copy)
        for filename in (opts.extra_files):
            if filename.startswith('/'):
                framework_fail(name, None,
                    'no absolute paths in extra_files please: ' + filename)

            elif '*' in filename:
                # Don't use wildcards in extra_files too much, as
                # globbing is slow.
                files.update(str(Path(f).relative_to(opts.srcdir))
                             for f in glob.iglob(str(in_srcdir(filename))))

            elif filename:
                files.add(filename)

            else:
                framework_fail(name, None, 'extra_file is empty string')

        # If we are only reporting hadrian dependencies, then skip the test
        # and add its dependencies to the global set
        if do_ways and config.only_report_hadrian_deps:
            do_ways = []
            config.hadrian_deps |= getTestOpts().hadrian_deps

        # Run the required tests...
        for way in do_ways:
            for io_manager in all_ways_and_io_managers[way]:
                if stopping():
                    break
                start = time.monotonic()
                try:
                    getTestOpts().io_manager_current = io_manager
                    await do_test(name ,way ,func ,args ,files)
                except KeyboardInterrupt:
                    stopNow()
                except Exception as e:
                    traceback.print_exc()
                    framework_fail(name, way, traceback.format_exc(),
                                runtime=time.monotonic() - start)
                finally:
                    getTestOpts().io_manager_current = None

        for skipped_way in set(all_ways) - set(do_ways):
            t.n_tests_skipped += len(all_ways_and_io_managers[skipped_way])

        if getTestOpts().expect == 'missing-lib': t.n_missing_libs += 1

        if config.cleanup and do_ways:
            try:
                cleanup()
            except Exception as e:
                framework_fail(name, None, 'Unhandled exception during cleanup: ' + str(e))

        package_conf_cache_file_end_timestamp = get_package_cache_timestamp();

        if package_conf_cache_file_start_timestamp != package_conf_cache_file_end_timestamp:
            framework_fail(name, None, 'Package cache timestamps do not match: ' + str(package_conf_cache_file_start_timestamp) + ' ' + str(package_conf_cache_file_end_timestamp))

    except Exception as e:
        framework_fail(name, None, 'Unhandled exception: ' + str(e))

async def do_test(name: TestName,
            way: WayName,
            func: Callable[..., Awaitable[PassFail]],
            args,
            files: Set[str]
            ) -> None:
    opts = getTestOpts()
    start = time.monotonic()

    io_manager = opts.io_manager_current
    full_name = name + '(' + way + ')' + io_manager_test_name_suffix(io_manager)
    test_n = len(allTestNames)
    progress_args = [ full_name, t.total_tests, test_n,
        [len(t.unexpected_passes),
         len(t.unexpected_failures),
         len(t.framework_failures)]]
    # For n = [0..100] - Report every test
    #     n = [100..1000] - Report every 10 tests
    #     n = [1000...10000] - report every 100 tests
    #     and so on...
    report_every = 10 ** max(0, floor(log(test_n, 10)) - 1)
    if t.total_tests % report_every == 0 and config.verbose <= 2:
        if_verbose(2, "=====> {1} of {2} {3}".format(*progress_args))
    else:
        if_verbose(3, "=====> {0} {1} of {2} {3}".format(*progress_args))

    update_terminal_title(progress_args)

    # Clean up prior to the test, so that we can't spuriously conclude
    # that it passed on the basis of old run outputs.
    cleanup()
    os.makedirs(str(opts.testdir))

    # Link all source files for this test into a new directory in
    # /tmp, and run the test in that directory. This makes it
    # possible to run tests in parallel, without modification, that
    # would otherwise (accidentally) write to the same output file.
    # It also makes it easier to keep the testsuite clean.

    for extra_file in files:
        src = in_srcdir(extra_file)
        dst = in_testdir(os.path.basename(extra_file.rstrip('/\\')))
        force_copy = opts.copy_files or arch("wasm32")
        if src.is_file():
            link_or_copy_file(src, dst, force_copy)
        elif src.is_dir():
            if dst.exists():
                shutil.rmtree(str(dst))
            dst.mkdir()
            lndir(src, dst, force_copy)
        else:
            if not config.haddock and os.path.splitext(extra_file)[1] == '.t':
                # When using a ghc built without haddock support, .t
                # files are rightfully missing. Don't
                # framework_fail. Test will be skipped later.
                pass
            else:
                framework_fail(name, way,
                    'extra_file does not exist: ' + extra_file,
                    runtime=time.monotonic() - start)

    if func.__name__ == 'run_command' or func.__name__ == 'makefile_test' or opts.pre_cmd:
        # When running 'MAKE' make sure 'TOP' still points to the
        # root of the testsuite.
        src_makefile = in_srcdir('Makefile')
        dst_makefile = in_testdir('Makefile')
        if src_makefile.exists():
            makefile = src_makefile.read_text(encoding='UTF-8')
            makefile = re.sub('TOP=.*', 'TOP=%s' % config.top, makefile, count=1)
            dst_makefile.write_text(makefile, encoding='UTF-8')

    if opts.pre_cmd:
        stdout_path = in_testdir(name, 'pre_cmd_stdout')
        stderr_path = in_testdir(name, 'pre_cmd_stderr')
        exit_code = await runCmd('cd "{0}" && {1}'.format(opts.testdir, override_options(opts.pre_cmd)),
                           stdout = stdout_path,
                           stderr = stderr_path,
                           print_output = config.verbose >= 3,
                           timeout_multiplier = opts.pre_cmd_timeout_multiplier
                           )

        # If user used expect_broken then don't record failures of pre_cmd
        if exit_code != 0 and opts.expect not in ['fail']:
            framework_fail(name, way, 'pre_cmd failed: {0}'.format(exit_code),
                           runtime=time.monotonic() - start)
            if_verbose(1, '** pre_cmd was "{0}".'.format(override_options(opts.pre_cmd)))
            stderr_contents = stderr_path.read_text(encoding='UTF-8', errors='replace')
            stdout_contents = stdout_path.read_text(encoding='UTF-8', errors='replace')
            if_verbose(1, 'stdout: {0}'.format(stdout_contents))
            if_verbose(1, 'stderr: {0}'.format(stderr_contents))
            # Don't continue and try to run the test if the pre_cmd fails.
            return

    result = await func(*[name,way] + args)
    runtime = time.monotonic() - start

    if opts.expect not in ['pass', 'fail', 'missing-lib']:
        framework_fail(name, way, 'bad expected ' + opts.expect, runtime=runtime)

    directory = _result_directory(opts)

    if way in opts.fragile_ways:
        if_verbose(1, '*** fragile test %s resulted in %s' % (full_name, 'pass' if result.passed else 'fail'))
        if result.passed:
            t.fragile_passes.append(TestResult(directory, name, 'fragile', way, io_manager, runtime=runtime))
        else:
            reason = '%s (fragile)' % result.reason if result.reason else 'fragile'
            t.fragile_failures.append(TestResult(directory, name, reason, way, io_manager,
                                                 stdout=result.stdout,
                                                 stderr=result.stderr,
                                                 diff=result.diff,
                                                 runtime=runtime))
    elif result.passed:
        if _expect_pass(way):
            t.expected_passes.append(TestResult(directory, name, "", way, io_manager,
                                                runtime=runtime))
        else:
            if_verbose(1, '*** unexpected pass for %s' % full_name)
            t.unexpected_passes.append(TestResult(directory, name, 'unexpected', way, io_manager,
                                                  runtime=runtime))
    else:
        if _expect_pass(way):
            reason = result.reason
            tag = result.tag
            if tag == 'stat':
                if_verbose(1, '*** unexpected stat test failure for %s' % full_name)
                t.unexpected_stat_failures.append(TestResult(directory, name, reason, way, io_manager,
                                                             runtime=runtime))
            else:
                if_verbose(1, '*** unexpected failure for %s' % full_name)
                tr = TestResult(directory, name, reason, way, io_manager,
                                stdout=result.stdout,
                                stderr=result.stderr,
                                diff=result.diff,
                                runtime=runtime)
                t.unexpected_failures.append(tr)
        else:
            # Only keep the reason: nothing reports the output of expected
            # failures.
            t.expected_failures.append(TestResult(directory, name, result.reason, way, io_manager,
                                                  runtime=runtime))

# Make is often invoked with -s, which means if it fails, we get
# no feedback at all. This is annoying. So let's remove the option
# if found and instead have the testsuite decide on what to do
# with the output.
def override_options(pre_cmd):
    if config.verbose >= 5 and pre_cmd.lower().startswith('$make'):
        return pre_cmd.replace(' -s'     , '') \
                      .replace('--silent', '') \
                      .replace('--quiet' , '')

    return pre_cmd

def framework_fail(name: Optional[TestName], way: Optional[WayName], reason: str,
                   runtime: Optional[float]=None) -> None:
    opts = getTestOpts()
    # framework_fail can be called before testdir is initialised,
    # so we need to take care not to blow up with the wrong way
    # and report the actual reason for the failure.
    try:
      directory = _result_directory(opts)
    except:
      directory = ''
    io_manager = opts.io_manager_current
    full_name = '%s(%s)%s' % (name, way, io_manager_test_name_suffix(io_manager))
    if_verbose(1, '*** framework failure for %s %s ' % (full_name, reason))
    name2 = name if name is not None else TestName('none')
    way2 = way if way is not None else WayName('none')
    if way not in opts.fragile_ways:
        # If the test is fragile then we rather report this as a fragile test failure
        t.framework_failures.append(TestResult(directory, name2, reason, way2, io_manager,
                                               runtime=runtime))

def framework_warn(name: TestName, way: WayName, reason: str) -> None:
    opts = getTestOpts()
    directory = _result_directory(opts)
    io_manager = opts.io_manager_current
    full_name = name + '(' + way + ')' + io_manager_test_name_suffix(io_manager)
    if_verbose(1, '*** framework warning for %s %s ' % (full_name, reason))
    t.framework_warnings.append(TestResult(directory, name, reason, way, io_manager))

# -----------------------------------------------------------------------------
# Generic command tests

# A generic command test is expected to run and exit successfully.
#
# The expected exit code can be changed via exit_code() as normal, and
# the expected stdout/stderr are stored in <testname>.stdout and
# <testname>.stderr.  The output of the command can be ignored
# altogether by using the setup function ignore_stdout instead of
# run_command.

async def run_command( name, way, cmd ):
    return await simple_run( name, WayName(''), override_options(cmd), '' )

async def makefile_test( name, way, target=None ):
    if target is None:
        target = name

    way_flags = '"' + ' '.join(config.way_flags[way]).replace('"', '\\"') + '"'

    cmd = '$MAKE -s --no-print-directory WAY_FLAGS={way_flags} {target}'.format(target=target, way_flags=way_flags)
    return await run_command(name, way, cmd)

# -----------------------------------------------------------------------------
# GHCi tests

async def ghci_script( name, way, script):
    flags = ' '.join(get_compiler_flags())
    way_flags = ' '.join(config.way_flags[way])

    # We pass HC and HC_OPTS as environment variables, so that the
    # script can invoke the correct compiler by using ':! $HC $HC_OPTS'
    cmd = ('HC={{compiler}} HC_OPTS="{flags}" {{compiler}} {way_flags} {flags}'
          ).format(flags=flags, way_flags=way_flags)
      # NB: put way_flags before flags so that flags in all.T can override others

    getTestOpts().stdin = script
    return await simple_run( name, way, cmd, getTestOpts().extra_run_opts )

async def ghci_multiunit_script( name, way, units, script):
    flags = ' '.join(get_compiler_flags())
    way_flags = ' '.join(config.way_flags[way])
    unit_flags = ' '.join(['-unit @%s' % unit for unit in units])

    # We pass HC and HC_OPTS as environment variables, so that the
    # script can invoke the correct compiler by using ':! $HC $HC_OPTS'
    cmd = ('HC={{compiler}} HC_OPTS="{flags}" {{compiler}} {way_flags} {flags} {units}'
          ).format(flags=flags, way_flags=way_flags, units=unit_flags)
      # NB: put way_flags before flags so that flags in all.T can override others

    getTestOpts().stdin = script
    return await simple_run( name, way, cmd, getTestOpts().extra_run_opts )

# -----------------------------------------------------------------------------
# Compile-only tests

async def compile( name, way, extra_hc_opts ):
    return await do_compile( name, way, False, None, [],  [], extra_hc_opts )

async def compile_artifact( name, way, extra_hc_opts ):
    # We suppress stderr so that the link output isn't compared
    return await do_compile( name, way, False, None, [], [], extra_hc_opts, should_link=True, compare_stderr=False )

async def compile_fail( name, way, extra_hc_opts ):
    return await do_compile( name, way, True, None, [], [], extra_hc_opts )

async def backpack_typecheck( name, way, extra_hc_opts ):
    return await do_compile( name, way, False, None, [], [], "-fno-code -fwrite-interface " + extra_hc_opts, backpack=True )

async def backpack_typecheck_fail( name, way, extra_hc_opts ):
    return await do_compile( name, way, True, None, [], [], "-fno-code -fwrite-interface " + extra_hc_opts, backpack=True )

async def backpack_compile( name, way, extra_hc_opts ):
    return await do_compile( name, way, False, None, [], [], extra_hc_opts, backpack=True )

async def backpack_compile_fail( name, way, extra_hc_opts ):
    return await do_compile( name, way, True, None, [], [], extra_hc_opts, backpack=True )

async def multimod_compile( name, way, top_mod, extra_hc_opts ):
    return await do_compile( name, way, False, top_mod, [], [], extra_hc_opts )

async def multimod_compile_fail( name, way, top_mod, extra_hc_opts ):
    return await do_compile( name, way, True, top_mod, [], [], extra_hc_opts )

async def multimod_compile_filter( name, way, top_mod, extra_hc_opts, filter_with, suppress_stdout=True ):
    return await do_compile( name, way, False, top_mod, [], [], extra_hc_opts, filter_with=filter_with, suppress_stdout=suppress_stdout )

async def multiunit_compile( name, way, units, extra_hc_opts ):
    return await do_compile( name, way, False, None, [], units, extra_hc_opts, srcs = [] )

async def multiunit_compile_fail( name, way, units, extra_hc_opts ):
    return await do_compile( name, way, True, None, [], units, extra_hc_opts, srcs = [] )

async def multi_compile( name, way, top_mod, extra_mods, extra_hc_opts ):
    return await do_compile( name, way, False, top_mod, extra_mods, [], extra_hc_opts)

async def multi_compile_fail( name, way, top_mod, extra_mods, extra_hc_opts ):
    return await do_compile( name, way, True, top_mod, extra_mods, [], extra_hc_opts)

async def make_depend( name, way, mods, extra_hc_opts ):
    return await do_make_depend( name, way, mods, [], extra_hc_opts )

async def make_depend_multiunit( name, way, units, extra_hc_opts ):
    return await do_make_depend( name, way, [], units, extra_hc_opts )

async def do_make_depend(name: TestName,
                   way: WayName,
                   srcs: List[str],
                   units: List[str],
                   extra_hc_opts: str
                   ) -> PassFail:
    """
    Run `ghc -M`. Each output has to be requested explicitly:

      * 'dep_makefile': write the -dep-makefile output and compare it
        against <name>.dep-makefile. Otherwise, -no-dep-makefile is passed.
      * 'dep_json': write the -dep-json output and compare it
        against <name>.dep-json.
      * 'dep_json_stdout': write the -dep-json-stdout and compare it with
        <name>.stderr
      * 'dep_makefile_stdout': write the -dep-makefile-stdout and compare it with
        <name>.stderr
    """
    opts = getTestOpts()

    def actual_file(kind: str) -> Path:
        return add_suffix(name, 'comp.' + kind)

    outputs = []
    output_flags = []
    if opts.dep_makefile == DepMode.FILE:
        outputs.append(('dep-makefile', normalise_dep_makefile))
        output_flags.append('-dep-makefile %s' % actual_file('dep-makefile'))
    elif opts.dep_makefile == DepMode.STDOUT:
        outputs.append(('stdout', normalise_dep_makefile))
        output_flags.append('-dep-makefile-stdout')

    if opts.dep_json == DepMode.FILE:
        outputs.append(('dep-json', normalise_dep_json))
        output_flags.append('-dep-json %s' % actual_file('dep-json'))
    elif opts.dep_json == DepMode.STDOUT:
        outputs.append(('stdout', normalise_dep_json))
        output_flags.append('-dep-json-stdout')

    # Somewhat non-sensical here, but `do_compile` outputs stdout and stderr into the same.
    # Then, it only applies the `normalise_errmsg_fun` to the output, and compares it against
    # <name>.stderr as the golden file.
    #
    # This is not really what we want in this situation, but it seems this requires more refactoring
    # of the `do_compile` function than what fendor is ready to commit to.
    # Thus, as a workaround, we simply add the normalisers for the stderr...
    stdout_normalisers = [ n for (k, n) in outputs if k == 'stdout' ]
    opts.extra_errmsg_normaliser = join_normalisers(opts.extra_errmsg_normaliser, normalise_slashes_, *stdout_normalisers)

    result = await do_compile( name, way, False, None, [], units,
                               ' '.join(output_flags + [extra_hc_opts]),
                               mode = '-M', srcs = srcs )
    if badResult(result) or opts.ignore_dep_outputs:
        return result

    for (kind, normaliser) in outputs:
        output_match = await compare_outputs(way, kind,
                           join_normalisers(opts.extra_normaliser, normalise_slashes_, normaliser),
                           find_expected_file(name, kind, way),
                           actual_file(kind))
        if not output_match:
            return failBecause(kind + ' mismatch', diff=output_match.diff)

    return passed()

async def do_compile(name: TestName,
               way: WayName,
               should_fail: bool,
               top_mod: Optional[Path],
               extra_mods: List[str],
               units: List[str],
               extra_hc_opts: str,
               should_link=False,
               compare_stderr=True,
               **kwargs
               ) -> PassFail:
    # print 'Compile only, extra args = ', extra_hc_opts

    result = await extras_build( way, extra_mods, extra_hc_opts )
    if badResult(result):
       return result

    assert result.hc_opts is not None
    extra_hc_opts = result.hc_opts

    result = await simple_build(name, way, extra_hc_opts, should_fail, top_mod, units, should_link, True, **kwargs)

    if badResult(result):
        return result

    # the actual stderr should always match the expected, regardless
    # of whether we expected the compilation to fail or not (successful
    # compilations may generate warnings).

    expected_stderr_file = find_expected_file(name, 'stderr', way)
    actual_stderr_file = add_suffix(name, 'comp.stderr')
    if compare_stderr:
        stderr_match = await compare_outputs(way, 'stderr',
                           join_normalisers(getTestOpts().extra_errmsg_normaliser,
                                            normalise_errmsg),
                           expected_stderr_file, actual_stderr_file,
                           whitespace_normaliser=getattr(getTestOpts(),
                                                         "whitespace_normaliser",
                                                         normalise_whitespace))
        if not stderr_match:
            return failBecause('stderr mismatch', diff=stderr_match.diff)

    opts = getTestOpts()
    if isGenericStatsTest():
        statsResult = check_generic_stats(TestName(name), way, opts.generic_stats_test)
        if badResult(statsResult):
            return statsResult

    # no problems found, this test passed
    return passed()

async def compile_cmp_asm(name: TestName,
                    way: WayName,
                    ext: str,
                    extra_hc_opts: str
                    ) -> PassFail:
    if extra_hc_opts:
        print('Compile only, extra args = ', extra_hc_opts)
    result = await simple_build(name + '.' + ext, way, '-keep-s-files -O ' + extra_hc_opts, False, None, [], False, False)

    if badResult(result):
        return result

    # the actual stderr should always match the expected, regardless
    # of whether we expected the compilation to fail or not (successful
    # compilations may generate warnings).

    expected_asm_file = find_expected_file(name, 'asm', way)
    actual_asm_file = add_suffix(name, 's')

    asm_match = await compare_outputs(way, 'asm',
                           join_normalisers(normalise_errmsg, normalise_asm),
                           expected_asm_file, actual_asm_file)
    if not asm_match:
        return failBecause('asm mismatch', diff=asm_match.diff)

    # no problems found, this test passed
    return passed()

async def compile_grep_asm(name: TestName,
                     way: WayName,
                     ext: str,
                     is_substring: bool,
                     extra_hc_opts: str
                     ) -> PassFail:
    if extra_hc_opts:
        print('Compile and grep asm, extra args = ', extra_hc_opts)
    result = await simple_build(name + '.' + ext, way, '-keep-s-files -O ' + extra_hc_opts, False, None, [], False, False)

    if badResult(result):
        return result

    expected_pat_file = find_expected_file(name, 'asm', way)
    actual_asm_file = add_suffix(name, 's')

    if not grep_output(join_normalisers(normalise_errmsg),
                       expected_pat_file, actual_asm_file,
                       is_substring):
        return failBecause('asm mismatch')

    # no problems found, this test passed
    return passed()

async def compile_grep_core(name: TestName,
                      way: WayName,
                      extra_hc_opts: str
                      ) -> PassFail:
    if extra_hc_opts:
        print('Compile only, extra args = ', extra_hc_opts)
    result = await simple_build(name + '.hs', way, '-ddump-to-file -dsuppress-all -ddump-simpl -O ' + extra_hc_opts, False, None, [], False, False)

    if badResult(result):
        return result

    expected_pat_file = find_expected_file(name, 'substr-simpl', way)
    actual_core_file = add_suffix(name, 'dump-simpl')

    if not grep_output(join_normalisers(normalise_errmsg),
                       expected_pat_file, actual_core_file):
        return failBecause('simplified core mismatch')

    # no problems found, this test passed
    return passed()

# -----------------------------------------------------------------------------
# Compile-and-run tests

async def compile_and_run__(name: TestName,
                      way: WayName,
                      top_mod: Optional[Path],
                      extra_mods: List[str],
                      extra_hc_opts: str,
                      backpack: bool=False,
                      compile_stderr: bool=False,
                      use_extension: bool=True
                      ) -> PassFail:
    # print 'Compile and run, extra args = ', extra_hc_opts

    result = await extras_build( way, extra_mods, extra_hc_opts )
    if badResult(result):
       return result
    assert result.hc_opts is not None
    extra_hc_opts = result.hc_opts
    assert extra_hc_opts is not None

    if way.startswith('ghci'): # interpreted...
        return await interpreter_run(name, way, extra_hc_opts, top_mod)
    else: # compiled...
        result = await simple_build(name, way, extra_hc_opts, False, top_mod, [], True, True, backpack = backpack)
        if badResult(result):
            return result

        if compile_stderr:
            expected_stderr_file = find_expected_file(name, 'ghc.stderr', way)
            actual_stderr_file = add_suffix(name, 'comp.stderr')
            ghc_stderr_match = await compare_outputs(way, 'stderr',
                           join_normalisers(getTestOpts().extra_errmsg_normaliser,
                                            normalise_errmsg),
                           expected_stderr_file, actual_stderr_file,
                           whitespace_normaliser=getattr(getTestOpts(),
                                                         "whitespace_normaliser",
                                                         normalise_whitespace))
            if not ghc_stderr_match:
                return failBecause('ghc.stderr mismatch', diff=ghc_stderr_match.diff)

        opts = getTestOpts()
        extension = exe_extension() if not opts.ignore_extension else ""

        cmd = './' + name + extension

        # we don't check the compiler's stderr for a compile-and-run test
        return await simple_run( name, way, cmd, getTestOpts().extra_run_opts )

async def compile_and_run( name, way, extra_hc_opts ):
    return await compile_and_run__( name, way, None, [], extra_hc_opts)

async def backpack_run( name, way, extra_hc_opts ):
    return await compile_and_run__( name, way, None, [], extra_hc_opts, backpack=True )

async def multimod_compile_and_run( name, way, top_mod, extra_hc_opts ):
    return await compile_and_run__( name, way, top_mod, [], extra_hc_opts)

async def multi_compile_and_run( name, way, top_mod, extra_mods, extra_hc_opts ):
    return await compile_and_run__( name, way, top_mod, extra_mods, extra_hc_opts)

async def warn_and_run( name, way, extra_hc_opts ):
    return await compile_and_run__( name, way, None, [], extra_hc_opts, compile_stderr = True)

async def static_stats( name, way ):
    opts = getTestOpts()
    return check_generic_stats(name, way, opts.generic_stats_test)

def metric_dict(name, way, metric, value) -> PerfStat:
    return Perf.PerfStat(
        test_env = config.test_env,
        test     = name,
        way      = way,
        metric   = metric,
        value    = value)



def check_generic_stats(name, way, get_stats):
    for (metric, gen_stat) in get_stats.items():
        res = report_stats(name, way, metric, gen_stat)
        if badResult(res):
            return res
    return passed()

def report_stats(name, way, metric, gen_stat):
    try:
        actual_val = gen_stat['current'](way)
    # Metrics can exit early by throwing a StatsException with the failure string.
    except StatsException as e:
        return failBecause(e.args[0])

    head_commit = Perf.commit_hash(GitRef('HEAD')) if Perf.inside_git_repo() else None
    if head_commit is None:
        return passed()

    result = passed()
    # Store the metric so it can later be stored in a git note.
    perf_stat = metric_dict(name, way, metric, actual_val)

    # If this is the first time running the benchmark, then pass.
    baseline = gen_stat['baseline'](way, head_commit) \
        if Perf.inside_git_repo() else None
    if baseline is None:
        metric_result = passed()
        perf_change = MetricChange.NewMetric
    else:
        deviation = gen_stat["deviation"]
        if deviation:
            tolerance_metric = RelativeMetricAcceptanceWindow(deviation)
        else:
            tolerance_metric = AlwaysAccept()
        (perf_change, metric_result) = Perf.check_stats_change(
            perf_stat,
            baseline,
            tolerance_metric,
            config.allowed_perf_changes,
            config.verbose >= 4)

    t.metrics.append(PerfMetric(change=perf_change, stat=perf_stat, baseline=baseline))

    # If any metric fails then the test fails.
    # Note, the remaining metrics are still run so that
    # a complete list of changes can be presented to the user.
    if not metric_result.passed:
        if config.ignore_perf_increases and perf_change == MetricChange.Increase:
            metric_result = passed()
        elif config.ignore_perf_decreases and perf_change == MetricChange.Decrease:
            metric_result = passed()

        result = metric_result
    return result

# -----------------------------------------------------------------------------
# Build a single-module program

async def extras_build(way: WayName, extra_mods, extra_hc_opts) -> PassFail:
    for mod, opts in extra_mods:
        result = await simple_build(mod, way, opts + ' ' + extra_hc_opts,
                should_fail=False,
                top_mod=None,
                units=[],
                link=False,
                addsuf=False)
        if not (mod.endswith('.hs') or mod.endswith('.lhs')):
            extra_hc_opts += ' %s' % Path(mod).with_suffix('.o')
        if badResult(result):
            return result

    return passed(hc_opts=extra_hc_opts)

async def simple_build(name: Union[TestName, str],
                 way: WayName,
                 extra_hc_opts: str,
                 should_fail: bool,
                 top_mod: Optional[Path],
                 units: List[str],
                 link: bool,
                 addsuf: bool,
                 backpack: bool = False,
                 suppress_stdout: bool = False,
                 filter_with: str = '',
                 # Override auto-detection of whether to use --make or -c etc.
                 mode: Optional[str] = None,
                 # Override the source files passed to the compiler.
                 # If None, then top_mod is used as the only source argument.
                 # Otherwise, use the sources and pass them to the ghc invocation.
                 srcs: Optional[List[str]] = None) -> Any:
    opts = getTestOpts()

    # Redirect stdout and stderr to the same file
    stdout = in_testdir(name, 'comp.stderr')
    stderr = subprocess.STDOUT if not suppress_stdout else None

    assert srcs is None or top_mod is None, 'srcs and top_mod are mutually exclusive'

    src_args: Union[str, Path]
    if srcs is not None:
        src_args = ' '.join(srcs)
    elif top_mod is not None:
        src_args = top_mod
    elif addsuf:
        if backpack:
            src_args = add_suffix(name, 'bkp')
        else:
            src_args = add_hs_lhs_suffix(name)
    else:
        src_args = Path(name)

    if mode is not None:
        to_do = mode
    elif top_mod is not None:
        to_do = '--make '
        if link:
            to_do = to_do + '-o ' + name
    elif backpack:
        if link:
            to_do = '-o ' + name + ' '
        else:
            to_do = ''
        to_do = to_do + '--backpack '
    elif link:
        to_do = '-o ' + name
    elif len(units) > 0:
        to_do = '--make'
    else:
        to_do = '-c' # just compile

    for u in units:
        to_do = to_do + ' -unit @%s' % u

    if isCompilerStatsTest():
        stats_file = statsFile(True, name)
        # Set a bigger chunk size to reduce variation due to additional under/overflowing
        # The tests are attempting to test how much work the compiler is doing by proxy of
        # bytes allocated. The additional allocations caused by stack overflow can cause
        # spurious failures if you trip over the limit (see #23439)
        extra_hc_opts += ' +RTS -kc128k -kb16k -V0 -t' + stats_file + ' --machine-readable -RTS'
    if backpack:
        extra_hc_opts += ' -outputdir ' + name + '.out'

    # Required by GHC 7.3+, harmless for earlier versions:
    if (getTestOpts().c_src or
        getTestOpts().cxx_src or
        getTestOpts().objc_src or
        getTestOpts().objcxx_src):
        extra_hc_opts += ' -no-hs-main '

    if getTestOpts().compile_cmd_prefix == '':
        cmd_prefix = ''
    else:
        cmd_prefix = getTestOpts().compile_cmd_prefix + ' '

    flags = ' '.join(get_compiler_flags() + config.way_flags[way])

    cmd = f'{cmd_prefix} {{compiler}} {to_do} {src_args} {flags} {extra_hc_opts}'

    if filter_with != '':
        cmd = cmd + ' | ' + filter_with

    output_file = perfStatsFile(True, name)

    exit_code = await runCmdPerf(
            opts.compiler_perf_counters,
            cmd,
            output_file,
            working_dir=opts.testdir,
            stdin=None, stdout=stdout, stderr=stderr,
            timeout_multiplier=opts.compile_timeout_multiplier)

    actual_stderr_path = in_testdir(name, 'comp.stderr')

    if exit_code != 0 and not should_fail:
        if config.verbose >= 1 and _expect_pass(way):
            print('Compile failed (exit code {0}) errors were:'.format(exit_code))
            dump_file(actual_stderr_path)

    # ToDo: if the sub-shell was killed by ^C, then exit

    if should_fail:
        if exit_code == 0:
            stderr_contents = actual_stderr_path.read_text(encoding='UTF-8', errors='replace')
            return failBecause('exit code 0', stderr=stderr_contents)
    else:
        if exit_code != 0:
            stderr_contents = actual_stderr_path.read_text(encoding='UTF-8', errors='replace')
            return failBecause('exit code non-0', stderr=stderr_contents)

    return passed()

# -----------------------------------------------------------------------------
# Run a program and check its output
#
# If testname.stdin exists, route input from that, else
# from /dev/null.  Route output to testname.run.stdout and
# testname.run.stderr.  Returns the exit code of the run.

async def simple_run(name: TestName, way: WayName, prog: str, extra_run_opts: str) -> Any:
    opts = getTestOpts()

    # figure out what to use for stdin
    if opts.stdin:
        stdin_arg = in_testdir(opts.stdin) # type: Optional[Path]
    elif in_testdir(name, 'stdin').exists():
        stdin_arg = in_testdir(name, 'stdin')
    else:
        stdin_arg = None

    stdout_arg = in_testdir(name, 'run.stdout')
    if opts.combined_output:
        stderr_arg = subprocess.STDOUT # type: Union[int, Path]
    else:
        stderr_arg = in_testdir(name, 'run.stderr')

    my_rts_flags = rts_flags(way)

    if opts.io_manager_current is not None:
        my_rts_flags += ' +RTS --io-manager={0} -RTS '.format(opts.io_manager_current)

    # Collect runtime stats if necessary:
    # isStatsTest and not isCompilerStatsTest():
    #   assume we are running a ghc compiled program. Collect stats.
    # isStatsTest and way == 'ghci':
    #   assume we are running a program via ghci. Collect stats
    stats_file = None # type: Optional[str]
    if isStatsTest() and (not isCompilerStatsTest() or way == 'ghci' or way == 'ghci-opt'):
        stats_file = statsFile(False, name)
        stats_args = ' +RTS -V0 -t' + stats_file + ' --machine-readable -RTS'
    else:
        stats_args = ''

    # Put extra_run_opts last: extra_run_opts('+RTS foo') should work.
    args = [prog, stats_args, my_rts_flags, extra_run_opts]
    if opts.target_wrapper is not None:
        args = [opts.target_wrapper] + args
    elif config.target_wrapper is not None:
        args = [config.target_wrapper] + args
    cmd = ' '.join(args)

    if opts.cmd_wrapper is not None:
        cmd = opts.cmd_wrapper(cmd)

    output_file = perfStatsFile(False, name)

    # Check that IO Manager is available
    if opts.io_manager_current is not None:
        available_io_managers = discover_io_managers(prog, opts.testdir)
        if opts.io_manager_current not in available_io_managers:
            framework_fail(name, way, 'IO Manager {} unexpectedly unavailable (available IO Managers: {}). `-non-threaded`/`-threaded` is only supported through way RTS flags (not manually added via test modifiers/args) when testing over IO Managers.'.format(opts.io_manager_current, available_io_managers))

    # run the command
    exit_code = await runCmdPerf(opts.compiler_perf_counters, cmd, output_file,
        working_dir=opts.testdir,
        stdin=stdin_arg, stdout=stdout_arg, stderr=stderr_arg,
        timeout_multiplier=opts.run_timeout_multiplier)

    # check the exit code
    if exit_code != opts.exit_code:
        if config.verbose >= 1 and _expect_pass(way):
            print('Wrong exit code for ' + name + '(' + way + ')' + '(expected', opts.exit_code, ', actual', exit_code, ')')
            dump_stdout(name)
            dump_stderr(name)
        message = format_bad_exit_code_message(exit_code)
        return failBecause(message,
                           stderr=read_stderr(name),
                           stdout=read_stdout(name))

    stderr_match = CompareOutput(True) if (opts.ignore_stderr or opts.combined_output) else await stderr_ok(name, way)
    if not stderr_match:
        # The diff already contains the mismatching stream; see Note [Redundant
        # output in test results].
        return failBecause('bad stderr',
                           stderr=None if stderr_match.diff else read_stderr(name),
                           stdout=read_stdout(name),
                           diff=stderr_match.diff)
    stdout_match = CompareOutput(True) if opts.ignore_stdout else await stdout_ok(name, way)
    if not stdout_match:
        return failBecause('bad stdout',
                           stderr=read_stderr(name),
                           stdout=None if stdout_match.diff else read_stdout(name),
                           diff=stdout_match.diff)

    check_hp = '-hT' in my_rts_flags and opts.check_hp
    check_prof = '-p' in my_rts_flags

    # exit_code > 127 probably indicates a crash, so don't try to run hp2ps.
    if check_hp and (exit_code <= 127 or exit_code == 251) and not await check_hp_ok(name):
        return failBecause('bad heap profile')
    if check_prof:
        prof_match = await check_prof_ok(name, way)
        if not prof_match:
            return failBecause('bad profile', diff=prof_match.diff)

    # Check the results of stats tests
    if isGenericStatsTest():
        statsResult = check_generic_stats(TestName(name), way, opts.generic_stats_test)
        if badResult(statsResult):
            return statsResult

    return passed()

def rts_flags(way: WayName) -> str:
    args = config.way_rts_flags.get(way, [])
    return '+RTS {0} -RTS'.format(' '.join(args)) if args else ''

# -----------------------------------------------------------------------------
# Run a program in the interpreter and check its output

async def interpreter_run(name: TestName,
                    way: WayName,
                    extra_hc_opts: str,
                    top_mod: Optional[Path]
                    ) -> PassFail:
    opts = getTestOpts()

    stdout = in_testdir(name, 'interp.stdout')
    stderr = in_testdir(name, 'interp.stderr')
    script = in_testdir(name, 'genscript')

    if opts.combined_output:
        framework_fail(name, WayName('unsupported'),
                       'WAY=ghci[-opt] and combined_output together is not supported')

    if top_mod is None:
        srcname = add_hs_lhs_suffix(name)
    else:
        srcname = Path(top_mod)

    delimiter = '===== program output begins here\n'

    pat = re.compile(r'-main-is (\w+)')
    res = pat.search(extra_hc_opts)
    main_is = res.group(1) if res else "Main.main"
    with script.open('w', encoding='UTF-8') as f:
        # set the prog name and command-line args to match the compiled
        # environment.
        f.write(':set prog ' + name + '\n')
        f.write(':set args ' + opts.extra_run_opts + '\n')
        # Add marker lines to the stdout and stderr output files, so we
        # can separate GHCi's output from the program's.
        f.write(':! echo ' + delimiter)
        f.write(':! echo 1>&2 ' + delimiter)
        # Set stdout to be line-buffered to match the compiled environment.
        f.write('System.IO.hSetBuffering System.IO.stdout System.IO.LineBuffering\n')
        # wrapping in GHC.TopHandler.runIO ensures we get the same output
        # in the event of an exception as for the compiled program.
        f.write('GHC.TopHandler.runIOFastExit {main_is} Prelude.>> Prelude.return ()\n'.format(main_is=main_is))

    stdin = in_testdir(opts.stdin if opts.stdin else add_suffix(name, 'stdin'))
    if stdin.exists():
        os.system('cat "{0}" >> "{1}"'.format(stdin, script))

    flags = ' '.join(get_compiler_flags() + config.way_flags[way])

    cmd = f'{{compiler}} {srcname} {flags} {extra_hc_opts}'

    if opts.cmd_wrapper is not None:
        cmd = opts.cmd_wrapper(cmd);

    cmd = f'cd "{opts.testdir}" && {cmd}'

    exit_code = await runCmd(cmd, script, stdout, stderr, timeout_multiplier=opts.run_timeout_multiplier)

    # split the stdout into compilation/program output
    split_file(stdout, delimiter,
               in_testdir(name, 'comp.stdout'),
               in_testdir(name, 'run.stdout'))
    split_file(stderr, delimiter,
               in_testdir(name, 'comp.stderr'),
               in_testdir(name, 'run.stderr'))

    # check the exit code
    if exit_code != getTestOpts().exit_code:
        if config.verbose >= 1 and _expect_pass(way):
            print('Wrong exit code for ' + name + '(' + way + ') (expected', getTestOpts().exit_code, ', actual', exit_code, ')')
            dump_stdout(name)
            dump_stderr(name)
        message = format_bad_exit_code_message(exit_code)
        return failBecause(message,
                           stderr=read_stderr(name),
                           stdout=read_stdout(name))

    # ToDo: if the sub-shell was killed by ^C, then exit

    stderr_match = CompareOutput(True) if opts.ignore_stderr else await stderr_ok(name, way)
    if not stderr_match:
        if _expect_pass(way):
            dump_stderr_for('comp', name)
        # See Note [Redundant output in test results].
        return failBecause('bad stderr',
                           stderr=None if stderr_match.diff else read_stderr(name),
                           stdout=read_stdout(name),
                           diff=stderr_match.diff)
    stdout_match = CompareOutput(True) if opts.ignore_stdout else await stdout_ok(name, way)
    if not stdout_match:
        if _expect_pass(way):
            dump_stderr_for('comp', name)
        return failBecause('bad stdout',
                           stderr=read_stderr(name),
                           stdout=None if stdout_match.diff else read_stdout(name),
                           diff=stdout_match.diff)
    return passed()

def split_file(in_fn: Path, delimiter: str, out1_fn: Path, out2_fn: Path):
    # See Note [Universal newlines].
    with in_fn.open('r', encoding='utf8', errors='replace', newline=None) as infile:
        with out1_fn.open('w', encoding='utf8', newline='') as out1:
            with out2_fn.open('w', encoding='utf8', newline='') as out2:
                line = infile.readline()
                while line.lstrip() != delimiter and line != '':
                    out1.write(line)
                    line = infile.readline()

                line = infile.readline()
                while line != '':
                    out2.write(line)
                    line = infile.readline()

# -----------------------------------------------------------------------------
# Utils
def get_compiler_flags() -> List[str]:
    opts = getTestOpts()

    flags = copy.copy(opts.compiler_always_flags)

    flags.append(opts.extra_hc_opts)

    if opts.outputdir is not None:
        flags.extend(["-outputdir", opts.outputdir])

    return flags

class CompareOutput:
    __slots__ = 'ok', 'diff'
    def __init__(self, ok: bool, diff: Optional[str]=None) -> None:
        self.ok = ok
        self.diff = diff
    def __bool__(self) -> bool:
        return self.ok

async def stdout_ok(name: TestName, way: WayName) -> CompareOutput:
   actual_stdout_file = add_suffix(name, 'run.stdout')
   expected_stdout_file = find_expected_file(name, 'stdout', way)

   extra_norm = join_normalisers(normalise_output, getTestOpts().extra_normaliser)

   check_stdout = getTestOpts().check_stdout
   if check_stdout is not None:
      actual_stdout_path = in_testdir(actual_stdout_file)
      return CompareOutput(check_stdout(actual_stdout_path, extra_norm))

   return await compare_outputs(way, 'stdout', extra_norm,
                          expected_stdout_file, actual_stdout_file)

def read_stdout( name: TestName ) -> str:
    path = in_testdir(name, 'run.stdout')
    if path.exists():
        return path.read_text(encoding='UTF-8', errors='replace')
    else:
        return ''

def read_diff( diff_file: Path ) -> Optional[str]:
    if diff_file.exists():
        diff = diff_file.read_text(encoding='UTF-8', errors='replace')
        diff_file.unlink()
        return diff or None
    else:
        return None

def dump_stdout( name: TestName ) -> None:
    s = read_stdout(name).strip()
    if s:
        print("Stdout (", name, "):")
        safe_print(s)

async def stderr_ok(name: TestName, way: WayName) -> CompareOutput:
   actual_stderr_file = add_suffix(name, 'run.stderr')
   expected_stderr_file = find_expected_file(name, 'stderr', way)

   return await compare_outputs(way, 'stderr',
                          join_normalisers(normalise_errmsg, getTestOpts().extra_errmsg_normaliser), \
                          expected_stderr_file, actual_stderr_file,
                          whitespace_normaliser=normalise_whitespace)

def read_comp_stderr( name: TestName ) -> str:
    path = in_testdir(name, 'comp.stderr')
    if path.exists():
        return path.read_text(encoding='UTF-8', errors='replace')
    else:
        return ''

def read_stderr_for( phase: str, name: TestName ) -> str:
    path = in_testdir(name, phase + '.stderr')
    if path.exists():
        return path.read_text(encoding='UTF-8', errors='replace')
    else:
        return ''

def read_stderr( name: TestName ) -> str:
    return read_stderr_for('run', name)

def dump_stderr_for( phase: str, name: TestName ) -> None:
    s = read_stderr_for(phase, name).strip()
    if s:
        print("Stderr ", phase, " (", name, "):")
        safe_print(s)

def dump_stderr( name: TestName ) -> None:
    dump_stderr_for('comp', name)
    dump_stderr_for('run', name)

def read_no_crs(f: Path) -> str:
    s = ''
    try:
        # See Note [Universal newlines].
        with f.open('r', encoding='utf8', errors='replace', newline=None) as h:
            s = h.read()
    except Exception:
        # On Windows, if the program fails very early, it seems the
        # files stdout/stderr are redirected to may not get created
        pass
    return s

def write_file(f: Path, s: str) -> None:
    # See Note [Universal newlines].
    with f.open('w', encoding='utf8', newline='') as h:
        h.write(s)

# Note [Universal newlines]
# ~~~~~~~~~~~~~~~~~~~~~~~~~
# We don't want to write any Windows style line endings ever, because
# it would mean that `make accept` would touch every line of the file
# when switching between Linux and Windows.
#
# Furthermore, when reading a file, it is convenient to translate all
# Windows style endings to '\n', as it simplifies searching or massaging
# the content.
#
# Solution: use `Path.open` instead of `open`
#  * when reading: use newline=None to translate '\r\n' to '\n'
#  * when writing: use newline='' to not translate '\n' to '\r\n'
#
# See https://docs.python.org/3/library/pathlib.html#pathlib.Path.open
#
# This should work with both python2 and python3, and with both mingw*
# as msys2 style Python.
#
# Do note that Path.open returns unicode strings. So we have to specify
# the expected encoding. But there is at least one file which is not
# valid utf8 (decodingerror002.stdout). Solution: use errors='replace'.
# Another solution would be to open files in binary mode always, and
# operate on bytes.

async def check_hp_ok(name: TestName) -> bool:
    opts = getTestOpts()

    # do not qualify for hp2ps because we should be in the right directory
    hp2psCmd = f'cd "{opts.testdir}" && {{hp2ps}} {name}'

    hp2psResult = await runCmd(hp2psCmd, print_output=True)

    actual_ps_path = in_testdir(name, 'ps')

    if hp2psResult == 0:
        if actual_ps_path.exists():
            if await does_ghostscript_work():
                gsResult = await runCmd(genGSCmd(actual_ps_path))
                if (gsResult == 0):
                    return True
                else:
                    print("hp2ps output for " + name + " is not valid PostScript")
                    return False
            else:
                return True # assume postscript is valid without ghostscript
        else:
            print("hp2ps did not generate PostScript for " + name)
            return  False
    else:
        print("hp2ps error when processing heap profile for " + name)
        return False

async def check_prof_ok(name: TestName, way: WayName) -> CompareOutput:
    expected_prof_file = find_expected_file(name, 'prof.sample', way)
    expected_prof_path = in_testdir(expected_prof_file)

    # Check actual prof file only if we have an expected prof file to
    # compare it with.
    if not expected_prof_path.exists():
        return CompareOutput(True)

    actual_prof_file = add_suffix(name, 'prof')
    actual_prof_path = in_testdir(actual_prof_file)

    if not actual_prof_path.exists():
        print("%s does not exist" % actual_prof_path)
        return CompareOutput(False)

    if actual_prof_path.stat().st_size == 0:
        print("%s is empty" % actual_prof_path)
        return CompareOutput(False)

    return await compare_outputs(way, 'prof', normalise_prof,
                            expected_prof_file, actual_prof_file,
                            whitespace_normaliser=normalise_whitespace)

# Compare expected output to actual output, and optionally accept the
# new output. Returns a truthy CompareOutput if output matched or was
# accepted, a falsy one (with the diff) otherwise. See Note [Output
# comparison] for the meaning of the normaliser and whitespace_normaliser
# parameters.
async def compare_outputs(
        way: WayName,
        kind: str,
        normaliser: OutputNormalizer,
        expected_file: Path,
        actual_file: Path,
        whitespace_normaliser: OutputNormalizer=lambda x:x) -> CompareOutput:

    # Respect ignore_stdout and ignore_stderr options
    if kind == 'stderr' and getTestOpts().ignore_stderr:
        return CompareOutput(True)
    if kind == 'stdout' and getTestOpts().ignore_stdout:
        return CompareOutput(True)

    expected_path = in_srcdir(expected_file)
    actual_path = in_testdir(actual_file)

    if expected_path.exists():
        expected_str = normaliser(read_no_crs(expected_path))
        # Create the .normalised file in the testdir, not in the srcdir.
        expected_normalised_file = add_suffix(expected_file, 'normalised')
        expected_normalised_path = in_testdir(expected_normalised_file)
    else:
        expected_str = ''
        # See Note [Null device handling]
        expected_normalised_path = Path(os.devnull)

    actual_raw = read_no_crs(actual_path)
    actual_str = normaliser(actual_raw)

    # See Note [Output comparison].
    if whitespace_normaliser(expected_str) == whitespace_normaliser(actual_str):
        return CompareOutput(True)
    else:
        if config.verbose >= 1 and _expect_pass(way):
            print('Actual ' + kind + ' output differs from expected:')

        # See Note [Null device handling]
        if expected_normalised_path != Path(os.devnull):
            write_file(expected_normalised_path, expected_str)

        actual_normalised_path = add_suffix(actual_path, 'normalised')
        write_file(actual_normalised_path, actual_str)

        diff_file = add_suffix(actual_path, 'diff')
        if config.verbose >= 1 and _expect_pass(way):
            # See Note [Output comparison].
            r = await runCmd('diff -uw "{0}" "{1}"'.format(null2unix_null(expected_normalised_path),
                                                        actual_normalised_path),
                        stdout=diff_file,
                        print_output=True)

            # If for some reason there were no non-whitespace differences,
            # then do a full diff
            if r == 0:
                r = await runCmd('diff -u "{0}" "{1}"'.format(null2unix_null(expected_normalised_path),
                                                           actual_normalised_path),
                           stdout=diff_file,
                           print_output=True)
        else:
            diff_file.open('ab').close() # Make sure the file exists still as
                                         # we will try to read it later

        if config.accept and (getTestOpts().expect == 'fail' or
                              way in getTestOpts().expect_fail_for):
            if_verbose(1, 'Test is expected to fail. Not accepting new output.')
            return CompareOutput(False, read_diff(diff_file))
        elif config.accept and actual_raw:
            if config.accept_platform:
                if_verbose(1, 'Accepting new output for platform "'
                              + config.platform + '".')
                expected_path = Path(str(expected_path) + '-' + config.platform)
            elif config.accept_os:
                if_verbose(1, 'Accepting new output for os "'
                              + config.os + '".')
                expected_path = Path(str(expected_path) + '-' + config.os)
            else:
                if_verbose(1, 'Accepting new output.')

            write_file(expected_path, actual_raw)
            return CompareOutput(True)
        elif config.accept:
            if_verbose(1, 'No output. Deleting "{0}".'.format(expected_path))
            expected_path.unlink()
            return CompareOutput(True)
        else:
            if config.unexpected_output_dir is not None:
                ghc_root = expected_path.relative_to(config.top.parent)
                out = config.unexpected_output_dir / ghc_root
                out.parent.mkdir(exist_ok=True, parents=True)
                write_file(out, actual_raw)

            return CompareOutput(False, read_diff(diff_file))

# Checks that each line from pattern_file is present in actual_file as
# a substring or regex pattern depending on is_substring.
def grep_output(normaliser: OutputNormalizer, pattern_file, actual_file, is_substring: bool=True):
    expected_path = in_srcdir(pattern_file)
    actual_path = in_testdir(actual_file)

    expected_patterns = read_no_crs(expected_path).strip().split('\n')
    actual_raw = read_no_crs(actual_path)
    actual_str = normaliser(actual_raw)

    success = True
    failed_patterns = []

    def regex_match(pat, actual):
        return re.search(pat, actual) is not None

    def substring_match(pat, actual):
        return pat in actual

    def is_match(pat, actual):
        if is_substring:
            return substring_match(pat, actual)
        else:
            return regex_match(pat, actual)

    for pat in expected_patterns:
        if not is_match(pat, actual_str):
            success = False
            failed_patterns.append(pat)

    if not success:
        print('Actual output does not contain the following patterns:')
        for pat in failed_patterns:
            print(pat)

    return success

# Note [Output comparison]
# ~~~~~~~~~~~~~~~~~~~~~~~~
# We do two types of output comparison:
#
# 1. To decide whether a test has failed. We apply a `normaliser` and an
#    optional `whitespace_normaliser` to the expected and the actual
#    output, before comparing the two.
#
# 2. To show as a diff to the user when the test indeed failed. We apply
#    the same `normaliser` function to the outputs, to make the diff as
#    small as possible (only showing the actual problem). But we don't
#    apply the `whitespace_normaliser` here, because it might completely
#    squash all whitespace, making the diff unreadable. Instead we rely
#    on the `diff` program to ignore whitespace changes as much as
#    possible (#10152).
#
# In addition, to aid CI users we will optionally collect all
# of the unexpected output that we encountered in the
# directory at config.unexpected_output_dir. The intent here is for this
# directory to be preserved as a CI artifact which can then
# be downloaded by the user and committed to their branch
# to address CI failures on platforms which they cannot
# test locally.


# Note [Null device handling]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~
# On windows the null device is 'nul' instead of '/dev/null'.
# This can in principle be easily solved by using os.devnull.
# Not doing so causes issues when python tries to read/write/open
# the null device.
#
# However this still leads to a problem when executing shell
# commands in the msys environment. Which again expect '/dev/null'.
#
# So what we do is use os.devnull and convert it to the string
# '/dev/null' for shell commands which are bound to run in a
# unix-like environment.

def null2unix_null(f: Path) -> str:
    if f == Path(os.devnull):
        return ('/dev/null')
    else:
        return f.as_posix()

def normalise_whitespace(s: str) -> str:
    # Merge contiguous whitespace characters into a single space.
    return ' '.join(s.split())

callSite_re = re.compile(r', called at (.+):[\d]+:[\d]+ in [<>\w\-\.]+:')

# A line:column location pointing inside 'libraries' (e.g. ghc-internal).
inLibrariesLoc_re = re.compile(
    r'(libraries[\\/]\S+?)'
    r':(?:\d+:\d+(?:-\d+)?|\(\d+,\d+\)-\(\d+,\d+\))' # line:col span
)

def normalise_callstacks(s: str) -> str:
    opts = getTestOpts()
    def repl(matches):
        location = matches.group(1)
        location = normalise_slashes_(location)
        return ', called at {0}:<line>:<column> in <package-id>:'.format(location)
    # Ignore line number differences in call stacks (#10834).
    s = re.sub(callSite_re, repl, s)
    # Ignore differences in line numbers pointing into internal libraries,
    # as those line numbers are not stable (e.g. adding a comment somewhere
    # in ghc-internal) (#27387).
    s = re.sub(inLibrariesLoc_re,
               lambda m: '{0}:<line>:<column>'.format(normalise_slashes_(m.group(1))),
               s)
    # Ignore the change in how we identify implicit call-stacks
    s = s.replace('from ImplicitParams', 'from HasCallStack')
    if not opts.keep_prof_callstacks:
        # Don't output prof callstacks. Test output should be
        # independent from the WAY we run the test.
        s = re.sub(r'CallStack \(from -prof\):(\n  .*)*\n?', '', s)
    return s

tyCon_re = re.compile(r'TyCon\s*\d+\#\#\d?\d?\s*\d+\#\#\d?\d?\s*', flags=re.MULTILINE)

def drop_lines_containing(s: str, needle: str) -> str:
    """
    Drop lines from `s` which contain `needle`.
    """
    if needle not in s:
        return s
    return ''.join(line for line in s.splitlines(keepends=True) if needle not in line)

def normalise_type_reps(s: str) -> str:
    """ Normalise out fingerprints from Typeable TyCon representations """
    return re.sub(tyCon_re, 'TyCon FINGERPRINT FINGERPRINT ', s)

def normalise_errmsg(s: str) -> str:
    """Normalise error-messages emitted via stderr"""
    # IBM AIX's `ld` is a bit chatty
    if opsys('aix'):
        s = s.replace('ld: 0706-027 The -x flag is ignored.\n', '')
    # remove " error:" and lower-case " Warning:" to make patch for
    # trac issue #10021 smaller
    s = modify_lines(s, lambda l: l.replace(' error:', ''))
    s = modify_lines(s, lambda l: l.replace(' Warning:', ' warning:'))
    s = normalise_callstacks(s)
    s = normalise_type_reps(s)

    # normalise slashes to minimise Windows/Unix filename differences,
    # but don't normalize backslashes in chars
    s = re.sub(r"(?<!('|‘))\\", '/', s)

    # Normalize the name of the GHC executable. Specifically,
    # this catches the cases that:
    #
    # * In cross-compilers ghc's executable name may include
    #   a target prefix (e.g. `aarch64-linux-gnu-ghc`)
    # * On Windows the executable name may mention the
    #   versioned name (e.g. `ghc-9.2.1`)
    s = s.replace(Path(config.compiler).name + ':', 'ghc:')

    # If somefile ends in ".exe" or ".exe:", zap ".exe" (for Windows)
    #    the colon is there because it appears in error messages; this
    #    hacky solution is used in place of more sophisticated filename
    #    mangling
    s = re.sub(r'([^\s])\.exe', r'\1', s)
    # Same thing for .wasm modules generated by the Wasm backend
    s = re.sub(r'([^\s])\.wasm', r'\1', s)
    # Same thing for .jsexe directories generated by the JS backend
    s = re.sub(r'([^\s])\.jsexe', r'\1', s)

    # hpc executable is given ghc suffix
    s = s.replace('hpc-ghc', 'hpc')

    # The inplace ghc's are called ghc-stage[123] to avoid filename
    # collisions, so we need to normalise that to just "ghc"
    s = (s.replace('ghc-stage1', 'ghc')
           .replace('ghc-stage2', 'ghc')
           .replace('ghc-stage3', 'ghc'))
    # Remove platform prefix (e.g. javascript-unknown-ghcjs) for cross-compiled tools
    # (ghc, ghc-pkg, unlit, etc.)
    s = re.sub(r'\w+(-\w+)*-ghc', 'ghc', s)
    s = re.sub(r'\w+(-\w+)*-unlit', 'unlit', s)

    # On windows error messages can mention versioned executables
    s = re.sub('ghc-[0-9.]+', 'ghc', s)
    s = re.sub('runghc-[0-9.]+', 'runghc', s)
    s = re.sub('hpc-[0-9.]+', 'hpc', s)
    s = re.sub('ghc-pkg-[0-9.]+', 'ghc-pkg', s)

    # Error messages sometimes contain these blurbs which can vary
    # spuriously depending upon build configuration (e.g. based on bignum
    # backend)
    s = re.sub('...plus ([a-z]+|[0-9]+) others',
                 '...plus N others', s)
    s = re.sub('...plus ([a-z]+|[0-9]+) instances involving out-of-scope types',
                 '...plus N instances involving out-of-scope types', s)

    # Also filter out bullet characters.  This is because bullets are used to
    # separate error sections, and tests shouldn't be sensitive to how the
    # the division happens.
    bullet = '•'
    s = s.replace(bullet, '')

    # Windows only, this is a bug in hsc2hs but it is preventing
    # stable output for the testsuite. See #9775. For now we filter out this
    # warning message to get clean output.
    if config.msys:
        s = re.sub('Failed to remove file (.*); error= (.*)$', '', s)
        s = re.sub(r'DeleteFile "(.+)": permission denied \(Access is denied\.\)(.*)$', '', s)

    # filter out unsupported GNU_PROPERTY_TYPE (5), which is emitted by LLVM10
    # and not understood by older binutils (ar, ranlib, ...)
    s = modify_lines(s, lambda l: re.sub(r'^(.+)warning: (.+): unsupported GNU_PROPERTY_TYPE (?:\(5\) )?type: 0xc000000(.*)$', '', l))

    s = re.sub(r'ld: warning: passed .* min versions \(.*\) for platform macOS. Using [\.0-9]+.','',s)
    s = s.replace('ld: warning: -sdk_version and -platform_version are not compatible, ignoring -sdk_version', '')
    # ignore superfluous dylibs passed to the linker.
    s = drop_lines_containing(s, 'ignoring unexpected dylib file')
    # ignore LLVM Version mismatch garbage; this will just break tests.
    s = drop_lines_containing(s, 'You are using an unsupported version of LLVM!')
    s = drop_lines_containing(s, 'System LLVM version:')
    s = drop_lines_containing(s, 'We will try though...')
    # ignore warning about strip invalidating signatures
    s = drop_lines_containing(s, 'strip: changes being made to the file will invalidate the code signature in')
    # clang may warn about unused argument when used as assembler
    s = drop_lines_containing(s, 'warning: argument unused during compilation:')
    # Emscripten displays cache info and old emcc doesn't support EMCC_LOGGING=0
    s = drop_lines_containing(s, 'cache:INFO:')
    # Old emcc warns when we export HEAP8 but new one requires it (see #26290)
    s = s.replace('warning: invalid item in EXPORTED_RUNTIME_METHODS: HEAP8\nwarning: invalid item in EXPORTED_RUNTIME_METHODS: HEAPU8\nemcc: warning: warnings in JS library compilation [-Wjs-compiler]\n','')

    if opsys('darwin'):
        # on newer versions of MacOS X, the shipped ranlib warns about object files with no symbols,
        # however, these are completely benign stubs.
        # See https://gitlab.haskell.org/ghc/ghc/-/issues/27116
        s = modify_lines(s, lambda l: re.sub(r'.*ranlib:.*has no symbols', '', l))
        # ranlib similarly warns about an archive in which no member defines a global symbol,
        # e.g. a library made up of modules that contain no declarations at all.
        s = drop_lines_containing(s, 'the table of contents is empty')
        # we also want to remove linker warnings having to do with undefined dynamic_lookup in combination with
        # making a single weak symbol undefined as this is dependent on other linker flags
        # See also https://github.com/haskell/process/pull/377
        s = drop_lines_containing(s, 'ld: warning: -U option is redundant when using -undefined dynamic_lookup')

    return s

# normalise a .prof file, so that we can reasonably compare it against
# a sample.  This doesn't compare any of the actual profiling data,
# only the shape of the profile and the number of entries.
def normalise_prof (s: str) -> str:

    # sip everything up to the line beginning "COST CENTRE"
    s = re.sub('^(.*\n)*COST CENTRE[^\n]*\n','',s)

    # sip results for CAFs, these tend to change unpredictably
    s = re.sub('\n[ \t]*(CAF|IDLE).*\n','\n',s)

    # XXX Ignore Main.main.  Sometimes this appears under CAF, and
    # sometimes under MAIN.
    s = re.sub('[ \t]*main[ \t]+Main.*\n','\n',s)

    # The next step assumes none of the fields have no spaces in, which is broke
    # when the src = <no location info>
    s = s.replace('no location info', 'no-location-info')

    # Source locations from internal libraries, remove the source location
    # > libraries/ghc-internal/src/path/Foo.hs:204:1-18
    # => ghc-internal/src/path/Foo.hs
    s = re.sub(r'\slibraries/(\S+)(:\S+){2}\s', r' \1 ', s)

    # Source locations from internal libraries, remove the source location
    # > libraries/ghc-internal/src/path/Foo.hs::(2,1)-(5,38)
    # => ghc-internal/src/path/Foo.hs
    s = re.sub(r'\slibraries/(\S+)(:\S+){1}\s', r' \1 ', s)

    # We have something like this:
    #
    # MAIN         MAIN  <built-in>                 53  0  0.0   0.2  0.0  100.0
    #  CAF         Main  <entire-module>           105  0  0.0   0.3  0.0   62.5
    #   readPrec   Main  Main_1.hs:7:13-16         109  1  0.0   0.6  0.0    0.6
    #   readPrec   Main  Main_1.hs:4:13-16         107  1  0.0   0.6  0.0    0.6
    #   main       Main  Main_1.hs:(10,1)-(20,20)  106  1  0.0  20.2  0.0   61.0
    #    ==        Main  Main_1.hs:7:25-26         114  1  0.0   0.0  0.0    0.0
    #    ==        Main  Main_1.hs:4:25-26         113  1  0.0   0.0  0.0    0.0
    #    showsPrec Main  Main_1.hs:7:19-22         112  2  0.0   1.2  0.0    1.2
    #    showsPrec Main  Main_1.hs:4:19-22         111  2  0.0   0.9  0.0    0.9
    #    readPrec  Main  Main_1.hs:7:13-16         110  0  0.0  18.8  0.0   18.8
    #    readPrec  Main  Main_1.hs:4:13-16         108  0  0.0  19.9  0.0   19.9
    #
    # then we remove all the specific profiling data, leaving only the cost
    # centre name, module, src, and entries, to end up with this: (modulo
    # whitespace between columns)
    #
    # MAIN      MAIN <built-in>         0
    # readPrec  Main Main_1.hs:7:13-16  1
    # readPrec  Main Main_1.hs:4:13-16  1
    # ==        Main Main_1.hs:7:25-26  1
    # ==        Main Main_1.hs:4:25-26  1
    # showsPrec Main Main_1.hs:7:19-22  2
    # showsPrec Main Main_1.hs:4:19-22  2
    # readPrec  Main Main_1.hs:7:13-16  0
    # readPrec  Main Main_1.hs:4:13-16  0

    # Apply final normaliser, usually used to restrict profile to cost centres from
    # the module being tested to avoid being polluted with cost centres from base.
    final_norm = getTestOpts().extra_prof_normaliser
    s = final_norm(s)

    # Split 9 whitespace-separated groups, take columns 1 (cost-centre), 2
    # (module), 3 (src), and 5 (entries). SCC names can't have whitespace, so
    # this works fine.
    s = re.sub(r'\s*(\S+)\s*(\S+)\s*(\S+)\s*(\S+)\s*(\S+)\s*(\S+)\s*(\S+)\s*(\S+)\s*(\S+)\s*',
            '\\1 \\2 \\3 \\5\n', s)
    return s

def normalise_slashes_( s: str ) -> str:
    s = s.replace('\\', '/')
    s = s.replace('//', '/')
    return s

def normalise_exe_( s: str ) -> str:
    s = s.replace('.exe', '')
    s = s.replace('.wasm', '')
    s = s.replace('.jsexe', '')
    return s

def normalise_output( s: str ) -> str:
    # remove " error:" and lower-case " Warning:" to make patch for
    # trac issue #10021 smaller
    s = modify_lines(s, lambda l: l.replace(' error:', ''))
    s = modify_lines(s, lambda l: l.replace(' Warning:', ' warning:'))
    # Remove a .exe extension (for Windows)
    # and .wasm extension (for the Wasm backend)
    # and .jsexe extension (for the JS backend)
    # This can occur in error messages generated by the program.
    s = re.sub(r'([^\s])\.exe', r'\1', s)
    s = re.sub(r'([^\s])\.wasm', r'\1', s)
    s = re.sub(r'([^\s])\.jsexe', r'\1', s)
    s = normalise_callstacks(s)
    s = normalise_type_reps(s)
    # ghci outputs are pretty unstable with -fexternal-dynamic-refs, which is
    # requires for -fPIC
    s = s.replace('  -fexternal-dynamic-refs\n', '')
    s = re.sub(r'ld: warning: passed .* min versions \(.*\) for platform macOS. Using [\.0-9]+.','',s)
    s = s.replace('ld: warning: -sdk_version and -platform_version are not compatible, ignoring -sdk_version', '')
    # ignore superfluous dylibs passed to the linker.
    s = drop_lines_containing(s, 'ignoring unexpected dylib file')
    # ignore LLVM Version mismatch garbage; this will just break tests.
    s = drop_lines_containing(s, 'You are using an unsupported version of LLVM!')
    s = drop_lines_containing(s, 'System LLVM version:')
    s = drop_lines_containing(s, 'We will try though...')
    # ignore warning about strip invalidating signatures
    s = drop_lines_containing(s, 'strip: changes being made to the file will invalidate the code signature in')
    # clang may warn about unused argument when used as assembler
    s = drop_lines_containing(s, 'warning: argument unused during compilation:')

    # strip the cross prefix if any
    s = re.sub(r'\w+(-\w+)*-ghc', 'ghc', s)

    return s

def normalise_asm( s: str ) -> str:
    lines = s.split('\n')
    # Only keep insuctions and labels not starting with a dot.
    metadata = re.compile('^[ \t]*\\..*$')
    out = []
    for line in lines:
      # Drop metadata directives (e.g. ".type")
      if not metadata.match(line):
        line = re.sub('@plt', '', line)
        ins = line.lstrip().split()
        # Drop empty lines.
        if not ins:
          continue
        # Drop operands, except for call insuctions.
        elif ins[0] == 'call':
          out.append(ins[0] + ' ' + ins[1])
        else:
          out.append(ins[0])
    return '\n'.join(out)

_WHITESPACE = re.compile(r"\s*")

def normalise_dep_json(s: str) -> str:
    """
    Normalise the jsonl output of `ghc -M -dep-json output.json`.

    We format the jsonl nicely, and replace absolute file paths.
    This also works on a formatted version of jsonl, e.g. when the json object is formatted
    over multiple lines
    """

    def normalise_includes(j):
        # only replace in jsonl objects that contain the "includes" key
        if isinstance(j, dict) and "includes" in j:
            # Absolute includes come from the toolchain (e.g. ghcversion.h, stdc-predef.h)
            # and are platform dependent, so we drop them.
            j["includes"] = sorted(
                p for p in j["includes"] if not __is_absolute_path(p)
            )
        return j

    decoder = json.JSONDecoder()
    objects = []
    m = _WHITESPACE.match(s)
    assert m is not None
    pos = m.end()
    try:
        while pos < len(s):
            obj, pos = decoder.raw_decode(s, pos)
            objects.append(normalise_includes(obj))
            m = _WHITESPACE.match(s, pos)
            assert m is not None
            pos = m.end()
    except json.JSONDecodeError:
        return s

    return "\n".join(
        json.dumps(o, indent=2, sort_keys=True, ensure_ascii=False) for o in objects
    )

def normalise_dep_makefile(s: str) -> str:
    """
    Normalise the Makefile output of `ghc -M`.

    We ensure the output is stable by sorting the rules and replacing absolute file paths.
    We filter out system file dependencies, as they are very hard to record in a platform independent way.
    """

    lines = s.split("\n")
    try:
        begin = lines.index("# DO NOT DELETE: Beginning of Haskell dependencies") + 1
        end = lines.index("# DO NOT DELETE: End of Haskell dependencies", begin)
    except ValueError:
        return s

    def normalise_rule(rule: str) -> Optional[str]:
        target, sep, dep = rule.partition(" : ")
        if __is_absolute_path(dep):
            if dep.endswith(("hi", "hi-boot")):
                return target + sep + __replace_absolute_path(dep)
            else:
                return None # Filter out system paths
        else:
            return target + sep + dep

    rules = sorted(r for r in map(normalise_rule, lines[begin:end]) if r is not None)
    return "\n".join(lines[:begin] + rules + lines[end:])

def __is_absolute_path(s: str) -> bool:
    return s.startswith("/")

def __replace_absolute_path(s: str) -> str:
    if s.startswith("/"):
        return "<absolute-path>/" + s.rsplit("/", 1)[-1]
    return s

def safe_print(s: str) -> None:
    s2 = s.encode(sys.stdout.encoding, errors='replace').decode(sys.stdout.encoding)
    print(s2)

def if_verbose( n: int, s: str ) -> None:
    if config.verbose >= n:
        safe_print(s)

def dump_file(f: Path):
    try:
        with f.open() as file:
            safe_print(file.read())
    except Exception:
        print('')

# -----------------------------------------------------------------------------
# Run a program in the interpreter and check its output

async def runCmdPerf(
        perf_counters: List[str],
        cmd: str,
        output_file: str,
        working_dir: Optional[Path] = None,
        **kwargs)  -> int:
    """
    Run a command under `perf stat`, collecting the given counters.

    Returns the exit code and a dictionary of the collected counter values.

    If given a 'working_dir', we generate a command looking like:

    .. code-block:: text

        cd $working_dir && perf stat ... $cmd

    This allows users to find the test directory by looking at the execution logs,
    and allows us to write 'perf' output files in the test directory.
    """
    if len(perf_counters) == 0 or config.perf_path is None:
        if working_dir:
            cmd = f"cd \"{working_dir}\" && {cmd}"

        exit_code = await runCmd(cmd, **kwargs)
        return exit_code

    perf_cmd_args: List[str] = [str(config.perf_path), 'stat', '-x\\;', '-o', output_file, '-e', ','.join(perf_counters), cmd]
    cmd = ' '.join(perf_cmd_args)
    if working_dir:
        cmd = f"cd \"{working_dir}\" && {cmd}"

    exit_code = await runCmd(cmd, **kwargs)
    return exit_code

async def runCmd(cmd: str,
           stdin: Union[None, Path]=None,
           stdout: Union[None, Path]=None,
           stderr: Union[None, int, Path]=None,
           timeout_multiplier=1.0,
           print_output=False) -> int:
    """
    Run a command enforcing a timeout and returning the exit code.

    The process's working directory is changed to 'working_dir'.
    """

    timeout_prog = strip_quotes(config.timeout_prog)
    timeout = str(int(ceil(config.timeout * timeout_multiplier)))

    # Format cmd using config. Example: cmd='{hpc} report A.tix'
    cmd = cmd.format(**config.__dict__)
    if_verbose(3, '%s< %s' % (cmd, stdin.name if isinstance(stdin, Path) else ''))

    stdin_file = stdin.open('rb') if stdin is not None else None
    stdout_buffer = b''
    stderr_buffer = b''

    hStdErr = asyncio.subprocess.PIPE
    if stderr is asyncio.subprocess.STDOUT:
        hStdErr = asyncio.subprocess.STDOUT

    try:
        # cmd is a complex command in Bourne-shell syntax
        # e.g (cd . && 'C:/users/simonpj/HEAD/inplace/bin/ghc-stage2' ...etc)
        # Hence it must ultimately be run by a Bourne shell. It's timeout's job
        # to invoke the Bourne shell

        proc = await asyncio.create_subprocess_exec(timeout_prog, timeout, cmd,
                                                   stdin=stdin_file,
                                                   stdout=asyncio.subprocess.PIPE,
                                                   stderr=hStdErr,
                                                   env=ghc_env
                                                   )

        stdout_buffer, stderr_buffer = await proc.communicate()
    finally:
        if stdin_file:
            stdin_file.close()
        if config.verbose >= 1 and print_output:
            if stdout_buffer:
                sys.stdout.buffer.write(stdout_buffer)
            if stderr_buffer:
                sys.stderr.buffer.write(stderr_buffer)

        if stdout is not None:
            if isinstance(stdout, Path):
                stdout.write_bytes(stdout_buffer)
            else:
                with io.open(stdout, 'wb') as f:
                    f.write(stdout_buffer)
        if stderr is not None:
            if isinstance(stderr, Path):
                stderr.write_bytes(stderr_buffer)

    if proc.returncode == 98:
        # The python timeout program uses 98 to signal that ^C was pressed
        stopNow()
    if proc.returncode == 99 and getTestOpts().exit_code != 99:
        # Only print a message when timeout killed the process unexpectedly.
        if_verbose(1, 'Timeout happened...killed process "{0}"...\n'.format(cmd))
    return proc.returncode # type: ignore

# Each message should be kept lowercase
def exit_code_specific_message(exit_code: int) -> str:
    messages = {99: "test timeout"}
    return messages.get(exit_code, "")

def format_bad_exit_code_message(exit_code: int) -> str:
    ex_msg = exit_code_specific_message(exit_code)
    if ex_msg == "":
        return 'bad exit code (%d)' % exit_code
    else:
        return ': '.join(['bad exit code (%d)' % exit_code, ex_msg])

# -----------------------------------------------------------------------------
# checking if ghostscript is available for checking the output of hp2ps
def genGSCmd(psfile: Path) -> str:
    return '{{gs}} -dNODISPLAY -dBATCH -dQUIET -dNOPAUSE "{0}"'.format(psfile)

does_ghostscript_work_cache = None

async def does_ghostscript_work() -> bool:
    """
    Detect whether Ghostscript is functional.
    """
    global does_ghostscript_work_cache
    if does_ghostscript_work_cache is not None:
        return does_ghostscript_work_cache

    def gsNotWorking(reason: str) -> None:
        print("GhostScript not available for hp2ps tests:", reason)

    if config.gs is None:
        does_ghostscript_work_cache = False
        return False

    try:
        if await runCmd(genGSCmd(config.top / 'config' / 'good.ps')) != 0:
            gsNotWorking("gs can't process good input")
            does_ghostscript_work_cache = False
            return False
    except Exception as e:
        gsNotWorking('error invoking gs on bad input: %s' % e)
        does_ghostscript_work_cache = False
        return False

    try:
        cmd = genGSCmd(config.top / 'config' / 'bad.ps') + ' >/dev/null 2>&1'
        if await runCmd(cmd) == 0:
            gsNotWorking('gs accepts bad input')
            does_ghostscript_work_cache = False
            return False
    except Exception as e:
        gsNotWorking('error invoking gs on bad input: %s' % e)
        does_ghostscript_work_cache = False
        return False

    does_ghostscript_work_cache = True
    return True

def add_suffix( name: Union[str, Path], suffix: str ) -> Path:
    if suffix == '':
        return Path(name)
    else:
        return Path(str(name) + '.' + suffix)

def add_hs_lhs_suffix(name: str) -> Path:
    if getTestOpts().c_src:
        return add_suffix(name, 'c')
    elif getTestOpts().cmm_src:
        return add_suffix(name, 'cmm')
    elif getTestOpts().cxx_src:
        return add_suffix(name, 'cpp')
    elif getTestOpts().objc_src:
        return add_suffix(name, 'm')
    elif getTestOpts().objcxx_src:
        return add_suffix(name, 'mm')
    elif getTestOpts().literate:
        return add_suffix(name, 'lhs')
    else:
        return add_suffix(name, 'hs')

def in_testdir(name: Union[Path, str], suffix: str='') -> Path:
    return getTestOpts().testdir / add_suffix(name, suffix)

def in_srcdir(name: Union[Path, str], suffix: str='') -> Path:
    srcdir = getTestOpts().srcdir
    if srcdir is None:
        return add_suffix(name, suffix)
    else:
        return srcdir / add_suffix(name, suffix)

def in_statsdir(name: Union[Path, str], suffix: str='') -> Path:
    dir = config.stats_files_dir
    if dir is None:
        raise TypeError('stats_files_dir is not set')
    return dir / add_suffix(name, suffix)

# Finding the sample output.  The filename is of the form
#
#   <test>.stdout[-ws-<wordsize>][-<platform>|-<os>][-<way>]
#
def find_expected_file(name: TestName, suff: str, way: WayName) -> Path:
    basename = add_suffix(name, suff)
    # Override the basename if the user has specified one, this will then be
    # subjected to the same name mangling scheme as normal to allow platform
    # specific overrides to work.
    basename = getTestOpts().use_specs.get(suff, basename)

    files = [str(basename) + ws + plat + way_ext
             for plat in ['-' + config.platform, '-' + config.os, '']
             for ws in ['-ws-' + config.wordsize, '']
             for way_ext in ['-' + way, '']]

    for f in files:
        if in_srcdir(f).exists():
            return Path(f)

    return basename

if config.msys:
    import stat
    def cleanup() -> None:
        testdir = getTestOpts().testdir_raw # type: Optional[Path]
        if testdir is None:
            return
        max_attempts = 5
        retries = max_attempts
        def on_error(function, path: str, excinfo):
            # At least one test (T11489) removes the write bit from a file it
            # produces. Windows refuses to delete read-only files with a
            # permission error. Try setting the write bit and try again.
            Path(path).chmod(stat.S_IWRITE)
            function(path)

        # On Windows we have to retry the delete a couple of times.
        # The reason for this is that a FileDelete command just marks a
        # file for deletion. The file is really only removed when the last
        # handle to the file is closed. Unfortunately there are a lot of
        # system services that can have a file temporarily opened using a shared
        # readonly lock, such as the built in AV and search indexer.
        #
        # We can't really guarantee that these are all off, so what we can do is
        # whenever after a rmtree the folder still exists to try again and wait a bit.
        #
        # Based on what I've seen from the tests on CI server, is that this is relatively rare.
        # So overall we won't be retrying a lot. If after a reasonable amount of time the folder is
        # still locked then abort the current test by throwing an exception, this so it won't fail
        # with an even more cryptic error.
        #
        # See #13162
        exception = None
        while retries > 0 and testdir.exists():
            time.sleep((max_attempts-retries)*6)
            try:
                shutil.rmtree(str(testdir), onerror=on_error, ignore_errors=False)
            except Exception as e:
                exception = e
            retries -= 1

        # Don't fail as framework error if cleanup fails here, just
        # print the warning and proceed. I've seen new failure mode
        # here on Windows Server 2025 and recent msys2 installation:
        # fifo.lnk is created as read-only and the on_error trick
        # above somehow doesn't work.
        #
        # For a local testsuite run, it's in %TEMP% that will be
        # periodically cleaned up anyway; for CI, there's post-job
        # cleanup and runner level cleanup. It's better to report
        # actual job pass/failure than to waste CPU cycles to spurious
        # Windows misery.
        if retries == 0 and testdir.exists():
            print(str_warn("Unable to remove folder '%s': %s\nUnable to start current test."
                            % (testdir, exception)))
else:
    def cleanup() -> None:
        testdir = getTestOpts().testdir_raw
        if testdir is not None and testdir.exists():
            shutil.rmtree(str(testdir), ignore_errors=False)


# -----------------------------------------------------------------------------
# Return a list of all the files ending in '.T' below directories roots.

def findTFiles(roots: List[str]) -> Iterator[str]:
    for root in roots:
        for path, dirs, files in os.walk(root, topdown=True):
            # Never pick up .T files in uncleaned .run directories.
            dirs[:] = [dir for dir in sorted(dirs)
                           if not dir.endswith(testdir_suffix)]
            for filename in files:
                if filename.endswith('.T'):
                    yield os.path.join(path, filename)

# -----------------------------------------------------------------------------
# Output a test summary to the specified file object

def summary(t: TestRun, file: TextIO, color=False, junit_path: Optional[Path]=None) -> None:

    file.write('\n')

    if t.unexpected_failures:
        # Count output blocks rather than results: a test failing in many ways
        # collapses to a single block.
        groups = groupTestOutput(t.unexpected_failures)
        if len(groups) <= MAX_SUMMARY_OUTPUT_TESTS:
            printTestOutputSummary(file, groups, color, junit_path)
        else:
            where = '; see {}'.format(junit_path) if junit_path else ''
            header = ('Unexpected failures (more than {}, output omitted{}):'
                      .format(MAX_SUMMARY_OUTPUT_TESTS, where))
            file.write(colored_if(color, Color.RED, header) + '\n')
            printTestInfosSummary(file, t.unexpected_failures)

    if t.unexpected_passes:
        header = 'Unexpected passes:'
        file.write(colored_if(color, Color.RED, header) + '\n')
        printTestInfosSummary(file, t.unexpected_passes)

    if t.unexpected_stat_failures:
        header = 'Unexpected stat failures:'
        file.write(colored_if(color, Color.RED, header) + '\n')
        printTestInfosSummary(file, t.unexpected_stat_failures)

    if t.framework_failures:
        header = 'Framework failures:'
        file.write(colored_if(color, Color.RED, header) + '\n')
        printTestInfosSummary(file, t.framework_failures)

    if t.framework_warnings:
        header = 'Framework warnings:'
        file.write(colored_if(color, Color.YELLOW, header) + '\n')
        printTestInfosSummary(file, t.framework_warnings)

    if stopping():
        warning = 'WARNING: Testsuite run was terminated early'
        file.write(colored_if(color, Color.YELLOW, warning) + '\n')

    printUnexpectedTests(file,
        [t.unexpected_passes, t.unexpected_failures,
         t.unexpected_stat_failures, t.framework_failures], color)

    if len(t.unexpected_failures) > 0 or \
        len(t.unexpected_stat_failures) > 0 or \
        len(t.unexpected_passes) > 0 or \
        len(t.framework_failures) > 0:
        summary_color = Color.RED
    else:
        summary_color = Color.GREEN

    assert t.start_time is not None
    summary_header = colored_if(color, summary_color, 'SUMMARY')
    file.write(summary_header + ' for test run started at '
               + t.start_time.strftime("%c %Z") + '\n'
               + str(datetime.datetime.now() - t.start_time).rjust(8)
               + ' spent to go through\n'
               + repr(t.total_tests).rjust(8)
               + ' total tests, which gave rise to\n'
               + repr(t.total_test_cases).rjust(8)
               + ' test cases, of which\n'
               + repr(t.n_tests_skipped).rjust(8)
               + ' were skipped\n'
               + repr(t.n_missing_libs).rjust(8)
               + ' had missing libraries\n'
               + '\n'
               + repr(len(t.expected_passes)).rjust(8)
               + ' expected passes\n'
               + repr(len(t.expected_failures)).rjust(8)
               + ' expected failures\n'
               + '\n'
               + repr(len(t.framework_failures)).rjust(8)
               + ' caused framework failures\n'
               + repr(len(t.framework_warnings)).rjust(8)
               + ' caused framework warnings\n'
               + repr(len(t.unexpected_passes)).rjust(8)
               + ' unexpected passes\n'
               + repr(len(t.unexpected_failures)).rjust(8)
               + ' unexpected failures\n'
               + repr(len(t.unexpected_stat_failures)).rjust(8)
               + ' unexpected stat failures\n'
               + repr(len(t.fragile_failures) + len(t.fragile_passes)).rjust(8)
               + ' fragile tests\n'
               + '\n')

def printUnexpectedTests(file: TextIO, testInfoss, color=False):
    unexpected = set(result.testname
                     for testInfos in testInfoss
                     for result in testInfos
                     if not result.testname.endswith('.T'))
    if unexpected:
        header = 'Unexpected results from:'
        file.write(colored_if(color, Color.RED, header) + '\n')
        file.write('TEST="' + ' '.join(sorted(unexpected)) + '"\n')
        file.write('\n')

# Per-stream cap on a failing test's output repeated in the final summary.
MAX_SUMMARY_OUTPUT_LINES = 100

# Above this many output blocks, skip repeating output entirely: the dump
# would drown out the summary.
MAX_SUMMARY_OUTPUT_TESTS = 20

# Note [Redundant output in test results]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# A failing test result carries up to three pieces of output: `diff`, `stdout`
# and `stderr`. For an output mismatch these overlap: the diff's `+` lines are
# the very stream that mismatched, normalised. Reporting both would print the
# same text twice, so the mismatching stream is dropped at the call sites in
# favour of the diff, which additionally shows what was expected. The *other*
# stream is kept: on a stdout mismatch, stderr is independent context.
#
# The drop is conditional on there being a diff at all: compare_outputs only
# runs `diff` when config.verbose >= 1, so under -v0 the stream is the only
# output there is.
#
# Note that, since the drop happens at result construction, it also affects the
# JUnit report (junit.py).

def strip_diff_header(diff: Optional[str]) -> Optional[str]:
    # Drop diff(1)'s ---/+++ lines: they name normalised files in the test
    # directory and carry timestamps, which would also keep otherwise
    # identical failures from being grouped.
    if diff is None:
        return None
    lines = diff.split('\n')
    if len(lines) >= 2 and lines[0].startswith('--- ') and lines[1].startswith('+++ '):
        return '\n'.join(lines[2:])
    return diff

def sorted_results(testInfos: List[TestResult]) -> List[TestResult]:
    return sorted(testInfos, key=lambda r: (r.testname.lower(), r.directory, r.way,
                                            r.io_manager or ''))

# A failure-output block: a representative result, its header-stripped diff,
# and the ways that share it.
OutputGroup = Tuple[TestResult, Optional[str], List[WayName]]

# Tests that fail identically in several ways (e.g. normal and g1) share one
# output block, with the ways collected in the header. Results from different
# IO Managers are kept in separate blocks, so that each header can name its IO
# Manager.
def groupTestOutput(testInfos: List[TestResult]) -> List[OutputGroup]:
    # Relies on dicts preserving insertion order.
    groups = {} # type: Dict[Tuple, OutputGroup]
    for result in sorted_results(testInfos):
        diff = strip_diff_header(result.diff)
        key = (result.testname, result.directory, result.io_manager,
               result.reason, diff, result.stdout, result.stderr)
        groups.setdefault(key, (result, diff, []))[2].append(result.way)
    return list(groups.values())

def printTestOutputSummary(file: TextIO,
                           groups: List[OutputGroup],
                           color: bool=False,
                           junit_path: Optional[Path]=None) -> None:
    # Repeat failing tests' captured output in the summary, so one needn't
    # hunt for it earlier in a possibly very long log; see #16720.
    header = '=====> Unexpected failures output summary'
    file.write(colored_if(color, Color.RED, header) + '\n\n')

    where = ', see {}'.format(junit_path) if junit_path else ''
    for result, diff, ways in groups:
        header = '=====> {}({}){} ({}) [{}]'.format(
            result.testname, ', '.join(ways), io_manager_test_name_suffix(result.io_manager),
            result.directory + os.sep, result.reason)
        file.write(colored_if(color, Color.RED, header) + '\n')
        # See Note [Redundant output in test results] for why these don't overlap.
        for label, contents in [('Output diff (expected vs actual):', diff),
                                ('Captured stdout:', result.stdout),
                                ('Captured stderr:', result.stderr)]:
            if contents and contents.strip():
                lines = contents.rstrip('\n').split('\n')
                if len(lines) > MAX_SUMMARY_OUTPUT_LINES:
                    omitted = len(lines) - MAX_SUMMARY_OUTPUT_LINES
                    lines = lines[:MAX_SUMMARY_OUTPUT_LINES] \
                        + ['... ({} more lines omitted{})'.format(omitted, where)]
                s = colored_if(color, Color.CYAN, label) + '\n' \
                    + ''.join(l + '\n' for l in lines)
                # Test output can contain characters that file's encoding
                # cannot represent; replace rather than crash (cf safe_print).
                enc = getattr(file, 'encoding', None) or 'utf-8'
                file.write(s.encode(enc, errors='replace').decode(enc))
    footer = '<===== end of unexpected failures output summary'
    file.write(colored_if(color, Color.RED, footer) + '\n\n')

def printTestInfosSummary(file: TextIO, testInfos):
    for result in sorted_results(testInfos):
        path = os.path.join(result.directory, result.testname)
        file.write('   {path} [{r.reason}] ({r.way}){io}\n'.format(
            r=result, path=path, io=io_manager_test_name_suffix(result.io_manager)))
    file.write('\n')

def modify_lines(s: str, f: Callable[[str], str]) -> str:
    s = '\n'.join([f(l) for l in s.splitlines()])
    if s and s[-1] != '\n':
        # Prevent '\ No newline at end of file' warnings when diffing.
        s += '\n'
    return s
