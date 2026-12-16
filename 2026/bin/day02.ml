open Core

let ring = "roygbv"
let position ring char = String.index_exn ring char

let distance ring current destination =
  let size = String.length ring in
  let current_pos = position ring current in
  let destination_pos = position ring destination in
  let distance = (destination_pos - current_pos + size) mod size in
  if distance = 0 then size else distance
;;

let total_distance ring instructions =
  String.to_list instructions
  |> List.fold ~init:('r', 0) ~f:(fun (current, total) destination ->
    let movement = distance ring current destination in
    destination, total + movement)
  |> snd
;;

let input = Advent.read_all "./puzzles/2/input.txt" |> String.strip
let () = total_distance ring input |> Fmt.pr "@Part 1 result: %d@."
let ideal_order = "rvbgyo"

let frequencies instructions =
  String.to_list instructions
  |> List.fold
       ~init:(Map.empty (module Char))
       ~f:(fun counts c ->
         Map.update counts c ~f:(function
           | None -> 1
           | Some n -> n + 1))
;;

let reorder instructions =
  let counts = frequencies instructions in
  String.to_list ideal_order
  |> List.map ~f:(fun c ->
    let count = Map.find counts c |> Option.value ~default:0 in
    String.init count ~f:(fun _ -> c))
  |> String.concat
;;

let () =
  input |> reorder |> total_distance ring |> Fmt.pr "@Part 2 result: %d@."
;;
