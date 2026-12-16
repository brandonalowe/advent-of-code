open Core

let frequencies (xs : int list) =
  List.fold
    xs
    ~init:(Map.empty (module Int))
    ~f:(fun m n ->
      Map.update m n ~f:(function
        | None -> 1
        | Some c -> c + 1))
;;

let ranked freq ~compare = Map.to_alist freq |> List.sort ~compare
let descending (_, c1) (_, c2) = Int.compare c2 c1
let ascending (_, c1) (_, c2) = Int.compare c1 c2
let take_x x ranked = List.take ranked x |> List.map ~f:fst
let lines = Advent.read_lines "./puzzles/1/input.txt"

let () =
  let result =
    lines
    |> List.map ~f:Int.of_string
    |> frequencies
    |> ranked ~compare:descending
    |> take_x 3
  in
  List.fold result ~init:1 ~f:(fun acc n -> acc * n)
  |> Fmt.pr "@Part 1 result: %d@."
;;

let () =
  let result =
    lines
    |> List.map ~f:Int.of_string
    |> frequencies
    |> ranked ~compare:ascending
    |> take_x 3
  in
  List.fold result ~init:1 ~f:(fun acc n -> acc * n)
  |> Fmt.pr "@Part 2 result: %d@."
;;
