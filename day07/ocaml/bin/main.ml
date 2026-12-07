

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
forms2 : MQ is +143,-26 from RS => ("MQ","RS", 143,-26)
forms3 : MR is at 13747,15166  => ("MR",13747,15166) numerics!

given some lines - a list of strings , we can classify and parse them appropriately

forms1 lines 
forms2 lines 
forms3 lines 
all_count lines 

*)
                                        
                                        



