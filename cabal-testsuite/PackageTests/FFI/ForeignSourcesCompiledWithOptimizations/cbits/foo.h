#ifndef FOO_H_
#define FOO_H_ 1

#ifndef FOO_C
#error "Required to pass FOO_C cpp define to compile"
#endif

int foo(int x);

#endif /* #ifndef FOO_H_ */
