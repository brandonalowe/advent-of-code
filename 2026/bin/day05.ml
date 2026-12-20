open Core

type button =
  | Append of int
  | Multiply of int
  | Divide of int
  | Replace of int * int
  | Octal
  | Backspace

let digit_char n = Char.of_int_exn (Char.to_int '0' + n)

let replace_digits value a b =
  Int.of_string
    (String.map (Int.to_string value) ~f:(fun c ->
       if Char.equal c (digit_char a) then digit_char b else c))
;;

let rec octal_digits n =
  if n < 8
  then Int.to_string n
  else octal_digits (n / 8) ^ Int.to_string (n mod 8)
;;

let to_octal_display value = Int.of_string (octal_digits value)

let apply_button button value =
  match button with
  | Append a -> (value * 10) + a
  | Multiply a -> value * a
  | Divide a -> value / a
  | Replace (a, b) -> replace_digits value a b
  | Octal -> to_octal_display value
  | Backspace -> value / 10
;;

let next_states buttons frontier =
  Set.fold frontier ~init:Int.Set.empty ~f:(fun next value ->
    List.fold buttons ~init:next ~f:(fun next button ->
      Set.add next (apply_button button value)))
;;

let reachable_numbers buttons =
  let rec explore presses seen frontier =
    if presses = 3
    then seen
    else (
      let next = next_states buttons frontier in
      let new_states = Set.diff next seen in
      explore (presses + 1) (Set.union seen new_states) new_states)
  in
  let initial = Int.Set.singleton 0 in
  explore 0 initial initial
;;

let parse_button token =
  let contents = String.sub token ~pos:1 ~len:(String.length token - 2) in
  match contents with
  | "bksp" -> Backspace
  | "oct" -> Octal
  | s when String.is_prefix s ~prefix:"*" ->
    Multiply (Int.of_string (String.drop_prefix s 1))
  | s when String.is_prefix s ~prefix:"/" ->
    Divide (Int.of_string (String.drop_prefix s 1))
  | s when String.is_substring s ~substring:"->" ->
    (match String.split s ~on:'>' with
     | [ a; b ] ->
       let a = String.drop_suffix a 1 in
       Replace (Int.of_string a, Int.of_string b)
     | _ -> failwith "Invalid replacement button")
  | s -> Append (Int.of_string s)
;;

let input = Advent.read_all "./puzzles/5/input.txt" |> String.strip
let tokens = input |> String.split ~on:' ';;

List.iter tokens ~f:print_endline;;

let buttons = input |> String.split ~on:' ' |> List.map ~f:parse_button

let () =
  Set.fold (reachable_numbers buttons) ~init:0 ~f:( + )
  |> Fmt.pr "@Part 1 result: %d@."
;;

let press_button button value =
  let result = apply_button button value in
  if result > 9999 then value else result
;;

let next_states buttons frontier =
  Set.fold frontier ~init:Int.Set.empty ~f:(fun next value ->
    List.fold buttons ~init:next ~f:(fun next button ->
      Set.add next (press_button button value)))
;;

let reachable_numbers buttons =
  let rec explore seen frontier =
    if Set.is_empty frontier
    then seen
    else (
      let next = next_states buttons frontier in
      let new_states = Set.diff next seen in
      explore (Set.union seen new_states) new_states)
  in
  let initial = Int.Set.singleton 0 in
  explore initial initial
;;

let () =
  Set.fold (reachable_numbers buttons) ~init:0 ~f:( + )
  |> Fmt.pr "@Part 2 result: %d@."
;;
