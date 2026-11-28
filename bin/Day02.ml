open Core
open Advent

let wrapping_area (l : int) (w : int) (h : int) : int =
  let p1 = l * w in
  let p2 = w * h in
  let p3 = l * h in
  let extra = p1 |> Int.min p2 |> Int.min p3 in
  (2 * p1) + (2 * p2) + (2 * p3) + extra
;;

let ribbon_length (l : int) (w : int) (h : int) : int =
  let bow = l * w * h in
  let wrap = (l + w + h - (l |> Int.max w |> Int.max h)) * 2 in
  bow + wrap
;;

let () =
  let lines = read_lines "./inputs/d02/input.txt" in
  let dimslist =
    List.map lines ~f:(fun line -> String.split line ~on:'x' |> List.map ~f:Int.of_string)
  in
  let res =
    List.fold dimslist ~init:0 ~f:(fun acc dims ->
      (match dims with
       | [ l; w; h ] -> wrapping_area l w h
       | _ -> failwith "bad parse")
      + acc)
  in
  let res2 =
    List.fold dimslist ~init:0 ~f:(fun acc dims ->
      (match dims with
       | [ l; w; h ] -> ribbon_length l w h
       | _ -> failwith "bad parse")
      + acc)
  in
  Printf.printf "\nPart 1: %i\nPart 2: %i\n" res res2
;;
