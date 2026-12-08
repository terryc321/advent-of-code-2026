(* dune exec ocaml 
opam switch create ocaml-lsp 5.3.0 
opam install core base ocaml-lsp-server ocamlformat

utilising core base from ~/.ocamlinit 

C-c C-b eval buffer
C-c C-e eval expression
C-x C-e eval expression 

bin/dune 
 changes needed to make utop in emacs work + others 
 need to add stdio since we use Stdio 
 preprocess jane street stuff 


dune init proj ocaml 

cd ocaml 
cd bin
dune build 
dune exec ocaml 


 *)
open Core

let () = Stdio.print_endline "Hello, World!"
let rec factorial (n : int) : int = if n = 1 then 1 else n * factorial (n - 1)
let a = factorial 5

(* 
aoc2026 day1
input is a list of numbers in a file "../input.txt"  

*)

let contents =
  let text = In_channel.read_all "../../input.txt" in
  let lines = String.split_lines text in
  List.map ~f:Int.of_string lines

let count_ints (nums : int list) : int Int.Map.t =
  List.fold nums ~init:Int.Map.empty ~f:(fun acc n ->
      Map.update acc n ~f:(function None -> 1 | Some count -> count + 1))

(* tops is a BAD algorithm it works in this case only because input has correct values 
   suppose have 5 , 4 , 4   shown a 6  , then becomes 6,4,4 instead of 6,5,4  
   so we must maintain an element of sorting when we check each element

let tops =
  let nums = contents in
  let counts = count_ints nums in  
  let (a,b,c) = (ref 0, ref 0 , ref 0) in 
  let (na, nb, nc) = (ref 0, ref 0 , ref 0) in   
  (
   Map.iteri counts ~f:(fun ~key ~data -> 
      Stdio.printf "%d appears %d times\n" key data ; 
      if data > !na then (na := data ; a := key ; ())
      else if data > !nb then (nb := data ; b := key ; ())
      else if data > !nc then (nc := data ; c := key ; ())
      else ()) ; 
   Out_channel.flush Out_channel.stdout ; 
   ((!a,!na),(!b,!nb),(!c,!nc)))
*)

(* let sorted_asc = *)
(*   List.sort pairs ~compare:(fun (_, b1) (_, b2) -> Int.compare b1 b2)    *)

(* ocamlformat does not format the buffer ?? huh  

ocamlformat --version

put .ocamlformat in project root with contents 
version=0.30.0
profile=default

now when we press ctrl + alt + tab the file gets automatically formatted
also automatically formatted on save ! 


*)

let run cmp : int list =
  let nums = contents in
  let counts = count_ints nums in
  let res = ref [] in
  Map.iteri counts ~f:(fun ~key ~data ->
      (* Stdio.printf "%d appears %d times\n" key data ;       *)
      let kv = (key, data) in
      let extra = kv :: !res in
      (* Int.descending or flip arguments around Int.compare *)
      let sorted = List.sort extra ~compare:cmp in
      let top3 = List.take sorted 3 in
      res := top3;
      ());
  Out_channel.flush Out_channel.stdout;
  match !res with
  | [ (a, _); (b, _); (c, _) ] -> [ a; b; c; a * b * c ]
  | _ -> failwith "Expected at least 3 distinct values in counts"

let part1 =
  let cmp = fun (_, b1) (_, b2) -> Int.compare b2 b1 in
  run cmp

let part2 =
  (* swap elements compare to get descending  *)
  let cmp = fun (_, b1) (_, b2) -> Int.compare b1 b2 in
  run cmp

let a = count_ints [ 1; 2; 3 ]

let _ =
  (match part1 with
  | [ a; b; c; d ] ->
      Stdio.printf "part 1 : %d , %d , %d give product %d \n" a b c d
  | _ -> failwith "Expected at least 4 values");
  match part2 with
  | [ a; b; c; d ] ->
      Stdio.printf "part 2 : %d , %d , %d give product %d \n" a b c d
  | _ -> failwith "Expected at least 4 values"

(* solution is brittle if the numbers exceed 64 bit size , Int.to_string may or may not do what we want
we could end up with garbage
no generic solution to this , just left to own devices 
*)
