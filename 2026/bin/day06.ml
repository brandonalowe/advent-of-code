open Core

let input = Advent.read_lines "./puzzles/6/input.txt"

let parse_line line =
  match String.split line ~on:'-' with
  | [ id; neighbours ] ->
    let id = Int.of_string id in
    let neighbours =
      String.split neighbours ~on:',' |> List.map ~f:Int.of_string
    in
    id, neighbours
  | _ -> failwith "Invalid instruction"
;;

let add_connection graph a b =
  let add_neighbour graph id neighbour =
    Map.update graph id ~f:(fun existing ->
      neighbour :: Option.value existing ~default:[])
  in
  graph
  |> fun graph ->
  add_neighbour graph a b |> fun graph -> add_neighbour graph b a
;;

let build_graph instructions =
  List.fold instructions ~init:Int.Map.empty ~f:(fun graph (id, neighbours) ->
    List.fold neighbours ~init:graph ~f:(fun graph neighbour ->
      add_connection graph id neighbour))
;;

let bfs graph start =
  let rec explore distance frontier distances =
    if List.is_empty frontier
    then distances
    else (
      let next_frontier, distances =
        List.fold
          frontier
          ~init:([], distances)
          ~f:(fun (next, distances) node ->
            let neighbours = Map.find graph node |> Option.value ~default:[] in
            List.fold
              neighbours
              ~init:(next, distances)
              ~f:(fun (next, distances) neighbour ->
                if Map.mem distances neighbour
                then next, distances
                else (
                  let distances =
                    Map.set distances ~key:neighbour ~data:(distance + 1)
                  in
                  neighbour :: next, distances)))
      in
      explore (distance + 1) next_frontier distances)
  in
  let initial_distances = Int.Map.singleton start 0 in
  explore 0 [ start ] initial_distances
;;

let instructions = List.map input ~f:parse_line
let graph = build_graph instructions

let corners =
  Map.to_alist graph
  |> List.filter_map ~f:(fun (id, neighbours) ->
    if List.length neighbours = 2 then Some id else None)
;;

let node_count = Map.length graph
let side_length = Int.of_float (Float.sqrt (Float.of_int node_count));;

assert (side_length * side_length = node_count);;

let a = List.hd_exn corners
let distances_a = bfs graph a

let adjacent_corners =
  List.filter corners ~f:(fun corner ->
    Map.find_exn distances_a corner = side_length - 1)
;;

let b = List.nth_exn adjacent_corners 0
let c = List.nth_exn adjacent_corners 1
let distances_b = bfs graph b
let distances_c = bfs graph c

let coordinates node distances_a distances_b distances_c side_length =
  let da = Map.find_exn distances_a node in
  let db = Map.find_exn distances_b node in
  let dc = Map.find_exn distances_c node in
  let x = (da - db + side_length - 1) / 2 in
  let y = (da - dc + side_length - 1) / 2 in
  x, y
;;

let centre =
  Map.to_alist graph
  |> List.find_exn ~f:(fun (node, _) ->
    let x, y =
      coordinates node distances_a distances_b distances_c side_length
    in
    x = (side_length - 1) / 2 && y = (side_length - 1) / 2)
  |> fst
;;

let () = centre |> Fmt.pr "@Part 1 result: %d@."

let orientations =
  [ 1, 0, 0, 1
  ; 1, 0, 0, -1
  ; -1, 0, 0, 1
  ; -1, 0, 0, -1
  ; 0, 1, 1, 0
  ; 0, 1, -1, 0
  ; 0, -1, 1, 0
  ; 0, -1, -1, 0
  ]
;;

let orient (a, b, c, d) (x, y) = (a * x) + (b * y), (c * x) + (d * y)

let find_transformations p1 p2 p3 t1 t2 t3 =
  List.find_map orientations ~f:(fun orientation ->
    let q1x, q1y = orient orientation p1 in
    let tx = fst t1 - q1x in
    let ty = snd t1 - q1y in
    let transform point =
      let x, y = orient orientation point in
      x + tx, y + ty
    in
    if Poly.equal (transform p2) t2 && Poly.equal (transform p3) t3
    then Some (orientation, tx, ty)
    else None)
;;

let p1 = coordinates 1 distances_a distances_b distances_c side_length
let p2 = coordinates 2 distances_a distances_b distances_c side_length
let p3 = coordinates 3 distances_a distances_b distances_c side_length
let t1 = 47, 30
let t2 = 29, 59
let t3 = 56, 35
let transformation = find_transformations p1 p2 p3 t1 t2 t3 |> Option.value_exn

let apply_transformation (orientation, tx, ty) point =
  let x, y = orient orientation point in
  x + tx, y + ty
;;

let answer =
  coordinates 2026 distances_a distances_b distances_c side_length
  |> apply_transformation transformation
;;

let () =
  let x, y = answer in
  Fmt.pr "@Part 2 result: %d,%d@." x y
;;
