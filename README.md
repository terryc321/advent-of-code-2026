# advent-of-code-2026

how cute are we trying to be

lets review aoc code in different languages , common lisp , 

# ocaml 

the very latest version of the ocaml compiler will not work with some lsp stuff , 
so if we downgrade compiler slightly then everything should work out the box 
there is again some setup involved but it should be *fairly* painless

```
opam create switch ocaml-lsp 5.3.0 
opam install core core_bench utop

we need to write an ocaml init file so it loads core libraries

~/.ocamlinit 
##use "topfind";;
#thread;;
#require "core.top";;
#require "ppx_jane";;
open Base;;

opam install ocaml-lsp-server ocamlformat dune 

```


# clojure

```
# check have clojure installed
clojure --version

# install deps-new whatever that is
clojure -Ttools install-latest :lib io.github.seancorfield/deps-new :as new

# go into day01 
cd code/advent-of-code-2026/day01

# create project directory {clojure} which namespace {aoc2026.day01} 
clojure -Tnew app :name aoc2026/day01 :target-dir clojure

```


# fsharp

```
sudo pacman -Syu dotnet-sdk
sudo pacman -S aspnet-runtime
# check sdk 
dotnet --list-sdks
# 10.0.114 [/usr/share/dotnet/sdk]
# add to .bashrc
export PATH="$PATH:$HOME/.dotnet/tools"

cd ~/code/advent-of-code-2026/day01 
dotnet new console -lang "F#" -o fsharp
```
