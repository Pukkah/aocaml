type direction =
  | Left
  | Right

let parse_instructions input =
  input
  |> String.split_on_char ','
  |> List.map (fun s ->
    let s' = String.trim s in
    ( (match s'.[0] with
       | 'L' -> Left
       | 'R' -> Right
       | _ -> failwith "Invalid direction")
    , int_of_string (String.sub s' 1 (String.length s' - 1)) ))
;;

let get_path instructions =
  let rec walk (x, y) (dx, dy) path = function
    | 0 -> path
    | n ->
      let x', y' = x + dx, y + dy in
      walk (x', y') (dx, dy) ((x', y') :: path) (n - 1)
  in
  let turn (dx, dy) = function
    | Left -> -dy, dx
    | Right -> dy, -dx
  in
  let rec go (x, y) (dx, dy) path = function
    | [] -> path
    | (direction, distance) :: instructions ->
      let dx', dy' = turn (dx, dy) direction in
      let path' = walk (x, y) (dx', dy') path distance in
      go (List.hd path') (dx', dy') path' instructions
  in
  go (0, 0) (0, 1) [ 0, 0 ] instructions
;;

let distance_of_point (x, y) = abs x + abs y

module PointSet = Set.Make (struct
    type t = int * int

    let compare = compare
  end)

let get_first_crossing path =
  let rec go set = function
    | [] -> None
    | point :: path' ->
      if PointSet.mem point set then Some point else go (PointSet.add point set) path'
  in
  go PointSet.empty (List.rev path)
;;

let part1 input = input |> parse_instructions |> get_path |> List.hd |> distance_of_point
let%test _ = part1 "R2, L3" = 5
let%test _ = part1 "R2, R2, R2" = 2
let test1 = "R5, L5, R5, R3"
let%test _ = part1 test1 = 12

let part2 input =
  input
  |> parse_instructions
  |> get_path
  |> get_first_crossing
  |> Option.get
  |> distance_of_point
;;

let test2 = "R8, R4, R4, R8"
let%test _ = part2 test2 = 4

let run ?input () =
  let input1, input2 =
    match input with
    | Some s -> s, s
    | None -> test1, test2
  in
  part1 input1 |> print_int;
  print_newline ();
  part1 input2 |> print_int;
  print_newline ()
;;
