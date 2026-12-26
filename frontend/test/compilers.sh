#!/bin/sh
# The front end is ordinary Fortran: every compiler installed here accepts it without a warning. compilers.sh BUILD_DIRECTORY
set -eu
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
cp "$1"/*.f90 "$work"
cd "$work"
for file in *.f90; do
    for year in f2008 f2018 f2023; do
        gfortran -std=$year -pedantic -Wall -Werror -c $file -o file.o
    done
    if command -v flang > /dev/null; then flang -std=f2018 -pedantic -Werror -c $file -o file.o; fi
    # external procedures without an interface are standard, LFortran wants an option for them
    if command -v lfortran > /dev/null; then lfortran --no-style-suggestions --implicit-interface -c $file -o file.o; fi
done
echo $(ls *.f90) "accepted by gfortran as Fortran 2008, 2018 and 2023$(command -v flang > /dev/null && echo ", Flang")$(command -v lfortran > /dev/null && echo ", LFortran")"
