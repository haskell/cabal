#!/bin/sh

compiling_foo="0"
have_o2="0"

for x in "${@}"; do
    case "${x}" in
        "-O2" )
            have_o2="1"
            ;;
        *foo.c* )
            compiling_foo="1"
            ;;
        @* )
            while IFS='' read -r LINE || [ -n "${LINE}" ]; do
                case "${LINE}" in
                    "-O2" | '"-O2"' )
                        have_o2="1"
                        ;;
                    *foo.c* | *'foo.c"'* )
                        compiling_foo="1"
                        ;;
                esac
            done < "${x#@}"
    esac
done

define=""
if [ "$compiling_foo" = "1" ]; then
    define="-DFOO_C"

    if [ "$have_o2" != "1" ]; then
        echo "By default cabal should compile C sources with -O2 but in this case the flag was not passed" >&2
        echo "C compiler received following command-line options: ${@}" >&2
        exit 1
    fi
fi

if command -v cc >/dev/null 2>&1; then
    cc $define "${@}"
elif command -v gcc >/dev/null 2>&1; then
    gcc $define "${@}"
elif command -v clang >/dev/null 2>&1; then
    clang $define "${@}"
else
    echo "Cannot find C compiler" >&2
    exit 1
fi
