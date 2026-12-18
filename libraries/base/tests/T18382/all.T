test('T18382',
     [unless(opsys('mingw32'), skip),
      all_available_io_managers,
     ],
     compile_and_run,
     [''])
