#!/bin/sh
# The programs of app/ in build/front_end: by F1, as in the chain from the seed, and by gfortran with all checks, with host- in front.
# F1 comes from ffc and the programs behind it from fortseed, at the commits in fpm.toml, or from the folders in FFC and FORTSEED.
# For Linux on x86-64
set -eu
cd "$(dirname "$0")/.."
b=build/front_end
mkdir -p $b
exec 9> $b/lock                                      # tests that start together build once
command -v flock > /dev/null && flock 9
place_of() {
  given=$(eval echo "\${$(echo "$1" | tr a-z A-Z):-}")
  if [ -n "$given" ]; then echo "$given"; return; fi
  revision=$(sed -n "s/^$1 = .*rev = \"\([0-9a-f]*\)\".*/\1/p" fpm.toml)
  folder=build/$1-$revision
  if [ "$(git -C "$folder" rev-parse HEAD 2> /dev/null)" != "$revision" ]; then
    mkdir -p "$folder"
    git -C "$folder" init -q
    git -C "$folder" fetch -q --depth 1 "https://github.com/lazy-fortran/$1" "$revision" >&2
    git -C "$folder" -c advice.detachedHead=false checkout -qf FETCH_HEAD >&2
  fi
  echo "$folder"
}
ffc=$(place_of ffc) fortseed=$(place_of fortseed)
sh "$fortseed/bootstrap.sh" x86_64
seed=$fortseed/build/x86_64
run=$(cat "$seed/run")
ln -sfn "$(realpath "$seed")" $b/chain
state=$(cat test/build_programs.sh src/*.f90 app/*.f90 "$ffc"/chain/* "$seed/state" | cksum)
[ "$(cat $b/state 2> /dev/null)" = "$state" ] && exit

# A program and behind each other the modules that it uses, each in front of those that use it
joined() {
  awk '
    function visit(file,   list, i, n) {
      if (file in done) return
      done[file] = 1
      n = split(uses[file], list, " ")
      for (i = 1; i <= n; i++) if (list[i] in home) visit(home[list[i]])
      print file
    }
    NR == 1 { first = FILENAME }
    /^ *module +[a-z]/ && $2 != "procedure" && $2 != "subroutine" && $2 != "function" { home[$2] = FILENAME }
    /^ *use +[a-z]/ { name = $2; sub(/,.*/, "", name); uses[FILENAME] = uses[FILENAME] " " name }
    END { visit(first) }' "$1" src/*.f90 | xargs cat
}
by_f1() { $run $b/f1 < $b/$1.f90 > $b/$1.a2; cat $b/$1.a2 "$ffc/chain/f1_runtime.a2" "$fortseed/runtime.a2" | $run "$seed/a2" > $b/$1; }
by_gfortran() {
  mkdir -p $b/host-$1-files
  gfortran -std=f2018 -Wall -Werror -O1 -g -fcheck=all -fsanitize=undefined -fno-sanitize-recover -J $b/host-$1-files -o $b/host-$1 $b/$1.f90 \
    "$fortseed/tests/bytes.f90"
}
cat "$fortseed/first_stage.f90" "$ffc/chain/f1.f90" | $run "$seed/f0" > $b/f1.a2
cat $b/f1.a2 "$fortseed/f0_runtime.a2" "$fortseed/runtime.a2" | $run "$seed/a2" > $b/f1
jobs=
for name in fortran_to_tree check_fortran write_module_interfaces; do
  joined app/$name.f90 > $b/$name.f90
  by_f1 $name & jobs="$jobs $!"
  by_gfortran $name & jobs="$jobs $!"
done
for job in $jobs; do wait "$job" || exit 1; done
echo "$state" > $b/state
