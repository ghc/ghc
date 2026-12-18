# Compile and run with default RTS options
test(
    'T25275_A',
    [
        extra_files(['TraceIpe.hs']),
        js_skip,
        all_available_io_managers
    ],
    multimod_compile_and_run,
    ['TraceIpe', ''],
)

# Compile and run with -lI
test(
    'T25275_B',
    [
        extra_files(['TraceIpe.hs']),
        extra_run_opts('+RTS -lI -RTS'),
        js_skip,
        all_available_io_managers
    ],
    multimod_compile_and_run,
    ['TraceIpe', ''],
)

# Compile and run with default RTS options
test(
    'T25275_C',
    [
        only_ways(['debug']),
        extra_files(['DebugIpe.hs']),
        all_available_io_managers,
    ],
    multimod_compile_and_run,
    ['DebugIpe', ''],
)

# Compile and run with -DI
test(
    'T25275_D',
    [
        only_ways(['debug']),
        extra_files(['DebugIpe.hs']),
        extra_run_opts('+RTS -DI -RTS'),
        all_available_io_managers,
    ],
    multimod_compile_and_run,
    ['DebugIpe', ''],
)
