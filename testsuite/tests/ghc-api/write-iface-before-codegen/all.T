def write_iface_test(name, opts, target):
    test(name,
         [extra_files(['A.hs', 'Main.hs', 'driver.hs']),
         js_broken(22352),
         # the driver spawns the C compiler and the assembler, and wasm has no
         # process support
         req_process,
         when(arch('wasm32'), skip)] + opts,
         makefile_test, [target])

write_iface_test('write-iface-before-codegen', [], 'write-iface-before-codegen')
write_iface_test('write-iface-after-caf-analysis', [], 'write-iface-after-caf-analysis')
write_iface_test('write-iface-after-caf-analysis-dyn', [unless(have_dynamic(), skip)],
                 'write-iface-after-caf-analysis DYN=-dynamic-too')
