open Core

let barcodes = Advent.read_lines "./puzzles/4/input.txt"

let valid_pattern barcode k =
  let slots = Array.create ~len:k None in
  let rec check i =
    if i = String.length barcode
    then true
    else (
      let colour = String.get barcode i in
      let slot = i mod k in
      if Char.equal colour '?'
      then check (i + 1)
      else (
        match slots.(slot) with
        | None ->
          slots.(slot) <- Some colour;
          check (i + 1)
        | Some existing -> Char.equal existing colour && check (i + 1)))
  in
  check 0
;;

let minimum_pattern barcode =
  let rec find k = if valid_pattern barcode k then k else find (k + 1) in
  find 1
;;

let () =
  List.sum (module Int) barcodes ~f:minimum_pattern
  |> Fmt.pr "@Part 1 result: %d@."
;;

let () =
  let barcode = String.concat barcodes in
  minimum_pattern barcode |> Fmt.pr "@Part 2 result: %d@."
;;
