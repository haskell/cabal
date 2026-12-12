#!/bin/sh

compiling_foo="0"
have_o2="0"

for x in "${@}"; do
    case "${x}" in
        "-O2" )
            have_o2="1"
            ;;
        *foo.cxx* )
            compiling_foo="1"
            ;;
        @* )
            while IFS='' read -r LINE || [ -n "${LINE}" ]; do
                case "${LINE}" in
                    "-O2" | '"-O2"' )
                        have_o2="1"
                        ;;
                    *foo.cxx | *foo.cxx* )
                        compiling_foo="1"
                        ;;
                esac
            done < "${x#@}"
    esac
done

define=""
if [ "$compiling_foo" = "1" ]; then
    define="-DFOO_CXX"

    if [ "$have_o2" != "1" ]; then
        echo "By default cabal should compile C++ sources with -O2 but in this case the flag was not passed" >&2
        echo "C++ compiler received following command-line options: ${@}" >&2
        exit 1
    fi
fi

if command -v c++ >/dev/null 2>&1; then
    c++ $define "${@}"
elif command -v g++ >/dev/null 2>&1; then
    g++ $define "${@}"
elif command -v clang++ >/dev/null 2>&1; then
    clang++ $define "${@}"
else
    echo "Cannot find C++ compiler" >&2
    exit 1
fi

