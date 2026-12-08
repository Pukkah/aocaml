let parse1 input =
  Util.get_lines input
  |> List.map (fun s ->
    match Util.parse_numbers s with
    | [ a; b; c ] -> a, b, c
    | _ -> failwith "invalid input")
;;

let parse2 input =
  let rec aux acc = function
    | [] -> acc
    | [ a1; b1; c1 ] :: [ a2; b2; c2 ] :: [ a3; b3; c3 ] :: tl ->
      aux ((a1, a2, a3) :: (b1, b2, b3) :: (c1, c2, c3) :: acc) tl
    | _ -> failwith "invalid input"
  in
  Util.get_lines input |> List.map Util.parse_numbers |> aux []
;;

let is_triangle (a, b, c) = a + b > c && a + c > b && b + c > a
let valid_triangle_count list = list |> List.filter is_triangle |> List.length

(* Solvers *)
let part1 input = input |> parse1 |> valid_triangle_count
let part2 input = input |> parse2 |> valid_triangle_count

(* Tests *)
let test = "101 301 501\n102 302 502\n103 303 503\n201 401 601\n202 402 602\n203 403 603"
let%test _ = part1 test = 3
let%test _ = part2 test = 6

let run ?(input = test) () =
  part1 input |> print_int;
  print_newline ();
  part2 input |> print_int;
  print_newline ()
;;
