#!/bin/sh
# After a change of the rules: writes the tables in src/. fortgram and the standard stand beside FortFront
set -eu
cd "$(dirname "$0")/.."
b=$PWD/build/rules
(cd rules && fpm install --prefix "$b" >&2)
for table in syntax_rules languages gnu_procedures; do
  case $table in syntax_rules) choice= ;; gnu_procedures) choice=gnu ;; *) choice=$table ;; esac
  "$b/bin/write_syntax_rules" $choice > "$b/$table.f90"
  mv "$b/$table.f90" src/$table.f90
done
