module Library

#if FSAC_INACTIVE_CODE_TEST
let defined = 1
#else
let notDefined = 2
#endif

#if COMPILED
let compiled = 3
#else
let interactive = 4
#endif
