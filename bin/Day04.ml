open Core
open Advent

let checkhash (salt : string) (x : int) : bool =
  let combo = salt ^ string_of_int x in
  let hash = Md5.digest_string combo |> Md5.to_binary in
  Char.equal hash.[0] '\x00'
  && Char.equal hash.[1] '\x00'
  && Char.to_int hash.[2] land 0xF0 = 0
;;

let checkhash2 (salt : string) (x : int) : bool =
  let combo = salt ^ Int.to_string x in
  let hash = Md5.digest_string combo |> Md5.to_binary in
  Char.equal hash.[0] '\x00' && Char.equal hash.[1] '\x00' && Char.equal hash.[2] '\x00'
;;

let search (salt : string) (f : string -> int -> bool) : int =
  let rec aux (x : int) : int = if f salt x then x else aux (x + 1) in
  aux 1
;;

let () =
  let salt = read_lines "./inputs/d04/input.txt" |> List.hd_exn in
  let res = search salt checkhash in
  let res2 = search salt checkhash2 in
  Printf.printf "\nPart 1: %i\nPart 2: %i\n" res res2
;;
