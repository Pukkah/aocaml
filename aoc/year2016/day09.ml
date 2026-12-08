let rec repeat s = function
  | 0 -> ""
  | n -> s ^ repeat s (n - 1)
;;

let decode s =
  let rec aux acc = function
    | "" -> acc
    | s when s.[0] = '(' ->
      Scanf.sscanf s "(%dx%d)%s@\n" (fun n m s ->
        let segment = String.sub s 0 (min n (String.length s)) in
        let rest = String.sub s (min n (String.length s)) (max 0 (String.length s - n)) in
        aux (acc ^ repeat segment m) rest)
    | s -> aux (acc ^ String.make 1 s.[0]) (String.sub s 1 (String.length s - 1))
  in
  aux "" s |> String.fold_left (fun acc c -> if c <> ' ' then acc + 1 else acc) 0
;;

let decode2 s =
  let rec aux acc = function
    | "" -> acc
    | s when s.[0] = '(' ->
      Scanf.sscanf s "(%dx%d)%s@\n" (fun n m s ->
        let segment = String.sub s 0 (min n (String.length s)) in
        let rest = String.sub s (min n (String.length s)) (max 0 (String.length s - n)) in
        aux (acc + (aux 0 segment * m)) rest)
    | s -> aux (acc + if s.[0] = ' ' then 0 else 1) (String.sub s 1 (String.length s - 1))
  in
  aux 0 s
;;

(* Tests = Part 1 *)
let%test _ = decode "ADVENT" = 6
let%test _ = decode "A(1x5)BC" = 7
let%test _ = decode "(3x3)XYZ" = 9
let%test _ = decode "A(2x2)BCD(2x2)EFG" = 11
let%test _ = decode "(6x1)(1x3)A" = 6
let%test _ = decode "X(8x2)(3x3)ABCY" = 18

(* Tests - Part 2 *)
let%test _ = decode2 "(3x3)XYZ" = 9
let%test _ = decode2 "X(8x2)(3x3)ABCY" = 20
let%test _ = decode2 "(27x12)(20x12)(13x14)(7x10)(1x12)A" = 241920
let%test _ = decode2 "(25x3)(3x3)ABC(2x3)XY(5x2)PQRSTX(18x9)(3x2)TWO(5x7)SEVEN" = 445

(* Runner *)
let run ?(input = "X(8x2)(3x3)ABCY") () =
  decode input |> print_int |> print_newline;
  decode2 input |> print_int |> print_newline
;;
