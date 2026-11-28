open Core
open Advent

let () =
  let lines = In_channel.read_lines "./inputs/d01-15/input.txt" in
  let chars = String.to_list (List.hd_exn lines) in
  let res =
    List.fold chars ~init:0 ~f:(fun acc c ->
      acc
      +
      match c with
      | ')' -> -1
      | '(' -> 1
      | _ -> 0)
  in
  let res2 =
    with_return (fun r ->
      List.foldi chars ~init:0 ~f:(fun i acc c ->
        let next_acc =
          acc
          +
          match c with
          | ')' -> -1
          | '(' -> 1
          | _ -> 0
        in
        if next_acc = -1 then r.return (i + 1) else next_acc))
  in
  Printf.printf "\nPart 1: %i\nPart 2: %i\n" res res2
;;
