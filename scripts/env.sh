# Source this file to put the project-local OCaml toolchain on PATH:
#   source scripts/env.sh
#
# Toolchain location (installed by the project setup):
#   opam root: ~/development/opam
#   opam bin:  ~/development/bin
export OPAMROOT="${OPAMROOT:-$HOME/development/opam}"
export OPAMROOTISOK=1
export PATH="$HOME/development/bin:$OPAMROOT/hft/bin:$PATH"
