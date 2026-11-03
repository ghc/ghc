test('T27690',
     [extra_files(['A.hs', 'B.hs', 'Main.hs', 'Err.hs', 'ErrMain.hs']),
      req_ghc_smp], # GHC -j needs an SMP RTS
     makefile_test, [])
