#ifndef FOO_H
#define FOO_H
#ifdef __cplusplus
extern "C" {
#endif

#ifndef FOO_CXX
#error "Required to pass FOO_CXX cpp define to compile"
#endif

int foo_cxx(int);

#ifdef __cplusplus
}
#endif
#endif // #ifndef FOO_H
