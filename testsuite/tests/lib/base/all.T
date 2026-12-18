test('DataTypeOrd', normal, compile_and_run, [''])
test('T16586', normal, compile_and_run, ['-O2'])
# Event-manager not supported on Windows
test('T16916', [when(opsys('mingw32'), skip), js_broken(22261), fragile(16966), req_ghc_with_threaded_rts], compile_and_run, ['-O2 -threaded -with-rtsopts="-I0" -rtsopts'])
test('T24672',
     [ when(opsys('mingw32'), skip)
     , js_broken(22261)
     , req_process
     # The threaded nonmoving-gc doesn't support forkProcess. See #27547
     , omit_ways(['nonmoving_thr', 'nonmoving_thr_ghc', 'nonmoving_thr_sanity']), all_available_io_managers]
     , compile_and_run, [''])
test('T17310', normal, compile, [''])
test('T19691', normal, compile, [''])
test('executablePath', [extra_run_opts(config.os), js_broken(22261), when(arch('wasm32'), fragile(23248)), omit_ghci], compile_and_run, [''])
test('T17472', normal, compile_and_run, [''])
test('T19569b', omit_ghci, compile_and_run, [''])
test('Monoid_ByteArray', normal, compile_and_run, [''])
test('Unsnoc', normal, compile_and_run, [''])
test('First-Semigroup-sconcat', normal, compile_and_run, [''])
test('First-Monoid-sconcat', normal, compile_and_run, [''])
test('Sort', normal, compile_and_run, [''])
test('InitsTails', normal, compile_and_run, [''])
test('CompareLength', normal, compile_and_run, [''])
test('T27905', normal, compile_and_run, [''])
