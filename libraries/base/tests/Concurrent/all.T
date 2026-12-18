test('Chan002', [extra_run_opts('100'), fragile(22836), all_available_io_managers], compile_and_run, [''])
test('Chan003',      [extra_run_opts('200'), all_available_io_managers], compile_and_run, [''])
test('ThreadDelay001', all_available_io_managers, compile_and_run, [''])
