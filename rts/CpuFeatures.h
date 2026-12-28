#pragma once

// Which vector registers the machine supports (conservative estimate).
//
// 0: no support for vector registers
// 1: support for 128-bit vector registers
// 2: support for 256-bit vector registers
// 3: support for 512-bit vector registers
extern int vectorSupportGlobalVar;

// Detects the features of the CPU. Called once by hs_init, before any Haskell
// code runs.
void initCpuFeatures(void);
