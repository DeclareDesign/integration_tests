#!/bin/bash
# Clone `main` of every package and install them, in order, into library/.
# The optional argument is a directory holding one package's checkout, which is
# used instead of its `main`: bash install.sh ~/git_projects/ri2
set -euo pipefail
cd "$(dirname "$0")"
candidate=${1:-}
rm -rf sources library
mkdir sources library
while read -r repo; do
  git clone --quiet --depth 1 --branch main "https://github.com/$repo.git" "sources/${repo##*/}" </dev/null &
done < packages.txt
wait
if [[ -n "$candidate" ]]; then
  package=$(sed -n 's/^Package: //p' "$candidate/DESCRIPTION")
  [[ -d "sources/$package" ]] || { echo "$package is not in packages.txt" >&2; exit 1; }
  rm -rf "sources/$package"
  mkdir "sources/$package"
  git -C "$candidate" archive HEAD | tar -xf - -C "sources/$package"
fi
export R_LIBS="$PWD/library${R_LIBS:+:$R_LIBS}"
while read -r repo; do
  package=${repo##*/}
  if [[ -d "sources/$package/.git" ]]; then
    echo "$package $(git -C "sources/$package" rev-parse --short HEAD)"
  else
    echo "$package $(git -C "$candidate" rev-parse --short HEAD) from $candidate"
  fi
  R CMD INSTALL --no-multiarch --no-docs -l library "sources/$package" </dev/null >library/install.log 2>&1 || { cat library/install.log; exit 1; }
done < packages.txt
