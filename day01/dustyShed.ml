(* Day 01 : Dusty Shed *)

(** input_file name is read from argv *)
let input_file = 
  if Array.length Sys.argv < 2 then 
    failwith ("Usage : " ^ Sys.argv.(0) ^ " input_file")
  else
    Sys.argv.(1)

let read_input () =
  let ic = open_in input_file in
  let ids = In_channel.input_lines ic |> List.map int_of_string in
  close_in ic;
  ids


(* Part 1 *)

(* assoc elem -> number, then sort by number decreasing *)

let rec assoc_incr key = function
  | (k, n) :: q when k = key -> (k, n+1)::q
  | (k, n) :: q -> (k,n) :: assoc_incr key q
  | [] -> [(key, 1)]


let part1 input =
  let denomb = List.fold_left (Fun.flip assoc_incr) [] input in
  match List.sort (fun (_, n0) (_, n1) -> -(compare n0 n1)) denomb with
  | (k0, n0) :: (k1, n1) :: (k2, n2) :: _ -> k0 * k1 * k2
  | _ -> assert false



(* Part 2 *)

(* Explain (very smartly) here if necessary *)

let part2 input =
  let denomb = List.fold_left (Fun.flip assoc_incr) [] input in
  match List.sort (fun (_, n0) (_, n1) -> compare n0 n1) denomb with
  | (k0, n0) :: (k1, n1) :: (k2, n2) :: _ -> k0 * k1 * k2
  | _ -> assert false
  
  


(** main *)
let () =
  let input = read_input () in
  Printf.printf "%d\n%d\n" (part1 input) (part2 input)