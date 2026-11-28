open Core
open Advent

let move = function
  | '^' -> 0, 1
  | 'v' -> 0, -1
  | '<' -> -1, 0
  | '>' -> 1, 0
  | _ -> failwith "parse fail"
;;

let process (houses : Pos.t Hash_set.t) (moves : char list) : unit =
  let _ =
    List.fold moves ~init:(0, 0) ~f:(fun pos dir ->
      let newpos = add_pairs pos (move dir) in
      Hash_set.add houses newpos;
      newpos)
  in
  ()
;;

let cyclep1 (moves : char list) : Pos.t Hash_set.t =
  let houses = Hash_set.create (module Pos) in
  Hash_set.add houses (0, 0);
  process houses moves;
  houses
;;

let cyclep2 (moves : char list) : Pos.t Hash_set.t =
  let houses = Hash_set.create (module Pos) in
  let santa = List.filteri moves ~f:(fun i _ -> i mod 2 = 0) in
  let bot = List.filteri moves ~f:(fun i _ -> i mod 2 = 1) in
  Hash_set.add houses (0, 0);
  process houses santa;
  process houses bot;
  houses
;;

let () =
  let moves = read_lines "./inputs/d03/input.txt" |> List.hd_exn |> String.to_list in
  let res = cyclep1 moves |> Hash_set.length in
  let res2 = cyclep2 moves |> Hash_set.length in
  Printf.printf "\nPart 1: %i\nPart 2: %i\n" res res2
;;
