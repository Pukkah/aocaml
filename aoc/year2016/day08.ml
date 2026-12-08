type operation =
  | Rect of int * int
  | RotateRow of int * int
  | RotateColumn of int * int

let rows, cols = 6, 50

let op_of_string s =
  if String.starts_with ~prefix:"rect" s
  then (
    let a, b = Scanf.sscanf s "rect %dx%d" (fun n1 n2 -> n1, n2) in
    Rect (a, b))
  else if String.starts_with ~prefix:"rotate row" s
  then (
    let y, by = Scanf.sscanf s "rotate row y=%d by %d" (fun n1 n2 -> n1, n2) in
    RotateRow (y, by))
  else if String.starts_with ~prefix:"rotate column" s
  then (
    let x, by = Scanf.sscanf s "rotate column x=%d by %d" (fun n1 n2 -> n1, n2) in
    RotateColumn (x, by))
  else failwith ("Unknown operation: " ^ s)
;;

let parse input = Util.get_lines input |> List.map op_of_string
let make_screen () = Array.make (rows * cols) false

let rect screen a b =
  for y = 0 to b - 1 do
    for x = 0 to a - 1 do
      screen.((y * cols) + x) <- true
    done
  done
;;

let rotate_row screen y by =
  let row_start = y * cols in
  let new_row =
    Array.init cols (fun x -> screen.(row_start + ((x - by + cols) mod cols)))
  in
  for x = 0 to cols - 1 do
    screen.(row_start + x) <- new_row.(x)
  done
;;

let rotate_column screen x by =
  let new_col =
    Array.init rows (fun y -> screen.(((y - by + rows) mod rows * cols) + x))
  in
  for y = 0 to rows - 1 do
    screen.((y * cols) + x) <- new_col.(y)
  done
;;

let apply_operation screen = function
  | Rect (a, b) -> rect screen a b
  | RotateRow (y, by) -> rotate_row screen y by
  | RotateColumn (x, by) -> rotate_column screen x by
;;

let test1 =
  "rect 3x2\nrotate column x=1 by 1\nrotate row y=0 by 4\nrotate column x=1 by 1"
;;

let run ?(input = test1) () =
  let screen = make_screen () in
  let operations = parse input in
  List.iter (apply_operation screen) operations;
  Array.fold_left (fun acc v -> if v then acc + 1 else acc) 0 screen |> print_int;
  print_newline ();
  Array.iteri
    (fun i v ->
       if i mod cols = 0 && i <> 0 then print_newline ();
       print_char (if v then '#' else ' '))
    screen;
  print_newline ()
;;
