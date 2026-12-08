let test =
  "............\n\
   ........0...\n\
   .....0......\n\
   .......0....\n\
   ....0.......\n\
   ......A.....\n\
   ............\n\
   ............\n\
   ........A...\n\
   .........A..\n\
   ............\n\
   ............"
;;

module CMap = Map.Make (Char)

module PSet = Set.Make (struct
    type t = int * int

    let compare = compare
  end)

type bounds =
  { width : int
  ; height : int
  }

let parse input =
  let rec aux row col acc = function
    | [] -> acc, { width = col; height = row + 1 }
    | '\n' :: tl -> aux (row + 1) 0 acc tl
    | '.' :: tl -> aux row (col + 1) acc tl
    | c :: tl -> aux row (col + 1) (CMap.add_to_list c (row, col) acc) tl
  in
  Base.String.to_list input |> aux 0 0 CMap.empty
;;

let within bounds (x, y) = x >= 0 && x < bounds.height && y >= 0 && y < bounds.width

let part1 input =
  let towers, bounds = parse input in
  let rec make_antinodes acc ((nx, ny) as node) = function
    | [] -> acc
    | (x, y) :: tl ->
      let dx, dy = nx - x, ny - y in
      let acc =
        PSet.add (nx + dx, ny + dy) acc |> PSet.add (nx - (2 * dx), ny - (2 * dy))
      in
      make_antinodes acc node tl
  in
  let rec make_all_antinodes acc = function
    | [] -> acc
    | hd :: tl -> make_all_antinodes (make_antinodes acc hd tl) tl
  in
  CMap.fold (fun _ v acc -> make_all_antinodes acc v) towers PSet.empty
  |> PSet.filter (within bounds)
  |> PSet.cardinal
;;

let part2 input =
  let towers, bounds = parse input in
  let rec make_antinodes acc ((nx, ny) as node) = function
    | [] -> acc
    | (x, y) :: tl ->
      let dx, dy = nx - x, ny - y in
      let acc =
        Seq.ints 0
        |> Seq.map (fun i -> nx + (i * dx), ny + (i * dy))
        |> Seq.take_while (within bounds)
        |> fun s -> PSet.add_seq s acc
      in
      let acc =
        Seq.ints 0
        |> Seq.map (fun i -> nx - (i * dx), ny - (i * dy))
        |> Seq.take_while (within bounds)
        |> fun s -> PSet.add_seq s acc
      in
      make_antinodes acc node tl
  in
  let rec make_all_antinodes acc = function
    | [] -> acc
    | hd :: tl -> make_all_antinodes (make_antinodes acc hd tl) tl
  in
  CMap.fold (fun _ p acc -> make_all_antinodes acc p) towers PSet.empty |> PSet.cardinal
;;

let run ?(input = test) () =
  part1 input |> print_int |> print_newline;
  part2 input |> print_int |> print_newline
;;
