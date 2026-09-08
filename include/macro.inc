#ifdef __GFORTRAN__
#define MACRO_SAME(A) A
#define MACRO_CAT2(A,B) MACRO_SAME(A)B
#define MACRO_CAT3(A,B,C) MACRO_CAT2(A,B)C
#define MACRO_CAT4(A,B,C,D) MACRO_CAT3(A,B,C)D
#define MACRO_CAT5(A,B,C,D,E) MACRO_CAT4(A,B,C,D)E
#define MACRO_CAT6(A,B,C,D,E,F) MACRO_CAT5(A,B,C,D,E)F
#define MACRO_STRINGIFY(A) "A"
#else
#define MACRO_CAT2(A,B) A ## B
#define MACRO_CAT3(A,B,C) A ## B ## C
#define MACRO_CAT4(A,B,C,D) A ## B ## C ## D
#define MACRO_CAT5(A,B,C,D,E) A ## B ## C ## D ## E
#define MACRO_CAT6(A,B,C,D,E, F) A ## B ## C ## D ## E ## F
#define MACRO_STRINGIFY(A) #A
#endif
#define macro_cat2 MACRO_CAT2
#define macro_cat3 MACRO_CAT3
#define macro_cat4 MACRO_CAT4
#define macro_stringify MACRO_STRINGIFY