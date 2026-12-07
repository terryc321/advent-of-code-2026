

(* #use "main.ml";; 

*)
let () = print_endline "Hello, World!"

let read_lines (filename : string) : string list =
  In_channel.with_open_text filename In_channel.input_lines

let _ = let cwd = Sys.getcwd () in 
        Printf.printf "Current directory: %s\n" cwd

(* let iter_lines (filename : string) (f : string -> unit) : unit = *)
(*   In_channel.with_open_text filename (fun ic -> *)
(*     let rec loop () = *)
(*       match In_channel.input_line ic with *)
(*       | Some line -> *)
(*           f line; *)
(*           loop () *)
(*       | None -> () *)
(*     in *)
(*     loop () *)
(*   ) *)

let lines = read_lines("../../input.txt")
let lines2 = List.map (fun line -> String.split_on_char ' ' line) lines 
(* 
see members of List module
#show List 
*)

(*
 strings are not equivalent ??

 "between" == "between";; 
 - : bool = false 

 String.equal "between" "between" 
 - : bool = true 

*)



(* form1 : DPRJ is between VF and QB 
            0    1  2       3  4   5 
*)
let classify1 line = 
  List.length line == 6 && 
  String.equal (List.nth line 1) "is" &&
  String.equal (List.nth line 2) "between" &&
  String.equal (List.nth line 4) "and"

let convert1 line = let src = List.nth line 0 in 
                    let dest = List.nth line 3 in
                    let dest2 = List.nth line 5 in                    
                    (src,dest,dest2)

let forms1 lines = let strs = List.filter classify1 lines in 
                   List.map convert1 strs


(*

MQ is +143,-26 from RS
 0  1  2          3  4
*)

let split_parse2 (s:string) : int * int = let vals = String.split_on_char ',' s in 
                     let v1 = List.nth vals 0 in 
                     let v2 = List.nth vals 1 in 
                     (int_of_string v1, int_of_string v2)

let classify2 line = 
  List.length line == 5 && 
  String.equal (List.nth line 1) "is" &&
  String.equal (List.nth line 3) "from" 

let convert2 line = let src = List.nth line 0 in 
                    let dest = List.nth line 4 in 
                    let (n1,n2) = split_parse2 (List.nth line 2) in  
                    (src,dest,n1,n2)

let forms2 lines = let strs = List.filter classify2 lines in 
                   List.map convert2 strs


(* 
MR is at 13747,15166 
0   1  2   3

split and parse "9306,12195" 

:: cons 
: has type of 
"asdf" string
(2,3) int * int  a tuple 
*)

let split_parse3 (s:string) : int * int = let vals = String.split_on_char ',' s in 
                     let v1 = List.nth vals 0 in 
                     let v2 = List.nth vals 1 in 
                     (int_of_string v1, int_of_string v2)

let classify3 line = 
  List.length line == 4 && 
  String.equal (List.nth line 1) "is" &&
  String.equal (List.nth line 2) "at" 

let convert3 line = let src = List.nth line 0 in 
                    let (n1,n2) = split_parse3 (List.nth line 3) in  
                    (src,n1,n2)

let forms3 lines = let strs = List.filter classify3 lines in 
                   List.map convert3 strs


(* count them all *)
let all_count lines = let f1 = forms1 lines in 
                      let f2 = forms2 lines in 
                      let f3 = forms3 lines in 
                      List.length f1 + List.length f2 + List.length f3

(* 

forms1 : DPRJ is between VF and QB => ("DPRJ", "VF", "QB")
form 1 is a between type
forms2 : MQ is +143,-26 from RS => ("MQ","RS", 143,-26)
form 2 is a displacement type 
forms3 : MR is at 13747,15166  => ("MR",13747,15166) numerics!
form3 is a position type 

given some lines - a list of strings , we can classify and parse them appropriately

forms1 lines 
forms2 lines 
forms3 lines 
all_count lines 

do we want to have a map between a string and an id - just a number so comparison quicker ??

find out how many different strings we have 
[string , id ]

we need some way to record where a particular label is located 
forms3 lines - is already done for us !

then we need to iterate over forms2 until they are all exhausted 

knowns ("GJWQ", 11056, 16399)
unknowns [ of type forms2 ] 

when we can compute an unknown - we remove it from the list 

                                        
exploring removing an id from a list , if we should need it 
                                         
let forms3b = let fn x = let (s,_,_) = x in 
                         let gjwq = String.equal s "GJWQ" in not gjwq in
              List.filter fn (forms3 lines2)

Some 3 : int option
None 

*)

let rec find_known 
          (id : string) 
          (knowns : (string * int * int) list) 
        : (string * int * int) option = 
  match knowns with 
  | [] -> None 
  | (src, x , y) :: t -> if String.equal src id then Some (src,x,y)
                         else find_known id t

(*
keep trying to expand knowns
knowns : [("GJWQ", 11056, 16399); ("TKTHV", 12851, 14625); ("NW", 10645, 11882);
unknowns : [("MQ", "RS", 143, -26); ("DV", "KQRTK", -142, -31);

is known RS , MQ is +143,-26 from RS 

*)

(* we can tell if we are making progress since the length of knowns returned will grow *)
let rec expand knowns unknowns = 
  match unknowns with
  | [] -> knowns  (* is dest in knowns list if so we can compute src ! *)
  | (src,dest,dx,dy) :: tl -> match find_known dest knowns with 
                                 | None -> expand knowns tl 
                                 | Some (_ , x , y) -> (* src is dx + x , dy + y *)
                                    let (x2,y2) = (dx + x , dy + y) in 
                                    (
                                      Printf.printf "found %s\n" dest ; 
                                      flush stdout ; 
                                    (* Printf.printf "Found %s at %d %d -> %s at %d %d \n" dest x y src src x2 y2 ; *)
                                    expand ((src, x2,y2) :: knowns ) tl
                                    )

let rec keep_expand knowns unknowns = 
  let ass = expand knowns unknowns in 
  let bss = expand ass unknowns in 
  if List.length bss = List.length ass then bss
  else keep_expand bss unknowns


let demo () = let lines = lines2 in 
              let knowns = (forms3 lines) in 
              let unknowns = (forms2 lines) in 
              keep_expand knowns unknowns





