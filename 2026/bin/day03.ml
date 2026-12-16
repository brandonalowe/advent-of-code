open Core

let grid = Advent.read_lines "./puzzles/3/input.txt"
let width = String.length (List.hd_exn grid)
let height = List.length grid
let is_tree grid x y = Char.equal (String.get (List.nth_exn grid y) x) '#'
let max_side width height x y = Int.min (width - x - 1) (height - y - 1)

let is_square grid x y side =
  is_tree grid (x + side) y
  && is_tree grid x (y + side)
  && is_tree grid (x + side) (y + side)
;;

let tree_positions grid =
  List.concat_mapi grid ~f:(fun y row ->
    String.to_list row
    |> List.filter_mapi ~f:(fun x c ->
      if Char.equal c '#' then Some (x, y) else None))
;;

let candidates =
  List.concat_map (tree_positions grid) ~f:(fun (x, y) ->
    List.init (max_side width height x y) ~f:(fun i -> x, y, i + 1))
;;

let squares =
  List.filter candidates ~f:(fun (x, y, side) -> is_square grid x y side)
;;

let answer = List.length squares
let () = answer |> Fmt.pr "@Part 1 result: %d@."
let in_bounds width height (x, y) = x >= 0 && x < width && y >= 0 && y < height

let corners_in_bounds width height points =
  List.for_all points ~f:(in_bounds width height)
;;

let corners x y dx dy =
  let a = x, y in
  let b = x + dx, y + dy in
  let c = x + dx - dy, y + dy + dx in
  let d = x - dy, y + dx in
  [ a; b; c; d ]
;;

let is_rotated_square grid width height x y dx dy =
  let points = corners x y dx dy |> List.tl_exn in
  corners_in_bounds width height points
  && List.for_all points ~f:(fun (x, y) -> is_tree grid x y)
;;

let vectors width height x y =
  let max_dx = Int.min (width - x - 1) (height - y - 1) in
  List.concat_map
    (List.init max_dx ~f:(fun i -> i + 1))
    ~f:(fun dx ->
      let max_dy = Int.min x (height - y - dx - 1) in
      List.map (List.init (max_dy + 1) ~f:Fn.id) ~f:(fun dy -> dx, dy))
;;

let candidates =
  List.concat_map (tree_positions grid) ~f:(fun (x, y) ->
    List.map (vectors width height x y) ~f:(fun (dx, dy) -> x, y, dx, dy))
;;

let squares =
  List.filter candidates ~f:(fun (x, y, dx, dy) ->
    is_rotated_square grid width height x y dx dy)
;;

let answer = List.length squares
let () = answer |> Fmt.pr "@Part 2 result: %d@."
