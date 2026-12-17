test('interp-cancellation',
     [ extra_files(['Main.hs'])
     , windows_skip
     , when(config.cross, skip)
     , req_process
     , req_interp
     , omit_ways(prof_ways)
     ],
     multimod_compile_and_run,
     ['Main.hs', '-package ghc -package ghci'])

test('interp-concurrent',
     [ extra_run_opts(f'"{config.libdir}"')
     , windows_skip
     , when(config.cross, skip)
     , req_th
     , unless(config.have_ext_interp, skip)
     , only_ways(['normal'])
     ],
     compile_and_run,
     ['-package ghc -threaded'])

# Only the normal way: the program must not be -threaded.
test('interp-stop-lingering',
     [ extra_files(['InterpStopLingeringTH.hs'])
     , pre_cmd('{compiler} -v0 -package ghci -outputdir iserv-build interp-stop-lingering-iserv.hs -o interp-stop-lingering-iserv')
     , extra_run_opts(f'"{config.libdir}"')
     , req_th
     , req_rts_linker
     , unless(config.have_ext_interp, skip)
     , when(config.cross, skip)
     , only_ways(['normal'])
     ],
     compile_and_run,
     ['-package ghc'])
