(* Day X : title *)

(** input_file name is read from argv *)
let input_file = 
  if Array.length Sys.argv < 2 then 
    failwith ("Usage : " ^ Sys.argv.(0) ^ " input_file")
  else
    Sys.argv.(1)

let read_input () =
  let i_c = open_in input_file in
  let program = In_channel.input_line i_c |> Option.get in
  close_in i_c;
  program
  


(* Part 1 *)

(* Explain here if necessary *)
(* I precompute the distances function
   then loop through the string computing each move cost
*)

let pos_of_color c =
  List.assoc c [
    ('r', 0);
    ('o', 1);
    ('y', 2);
    ('g', 3);
    ('b', 4);
    ('v', 5)
  ]


(* distance from a to b *)
let dist a b =
  if a = b then 6 else (6 + pos_of_color b - pos_of_color a) mod 6 


let part1 input =
  let rec loop curr_pos i =
    if i >= String.length input then 
      0
    else
      dist curr_pos input.[i] + loop input.[i] (i+1)
  in
  loop 'r' 0



(* Part 2 *)

(* Greedy reordering : I want first all the r, then all the v, etc *)

let reorder program =
  let arr = String.to_seq program |> Array.of_seq in
  let pos c =
    String.index "rvbgyo" c
  in
  Array.sort (fun c0 c1 -> compare (pos c0) (pos c1)) arr;
  arr |> Array.to_seq |> String.of_seq

let part2 input =
  reorder input |> part1
  
  


(** main *)
let () =
  let input = read_input () in
  Printf.printf "%d\n%d\n" (part1 input) (part2 input)


