let test =
  "11-22,95-115,998-1012,1188511880-1188511890,222220-222224,1698522-1698528,446443-446449,38593856-38593862,565653-565659,824824821-824824827,2121212118-2121212124"
;;

let split n =
  let open Base.Int in
  let digits = n |> float |> log10 |> floor |> int_of_float |> succ in
  if digits mod 2 <> 0
  then -1, 1
  else (
    let divisor = 10 ** (digits / 2) in
    n / divisor, n mod divisor)
;;

(* digits = floor(log₁₀(n)) + 1 *)
(* divisor = 10^(digits/2) *)
(* If n = number of digits *)
(* First half = floor(number ÷ 10^(n/2)) *)
(* Second half = number mod 10^(n/2) *)

let parse input =
  String.split_on_char ',' input
  |> List.map (fun s -> Scanf.sscanf s "%d-%d" (fun a b -> a, b))
;;

let solve input =
  let sum = ref 0 in
  parse input
  |> List.iter (fun (a, b) ->
    for n = a to b do
      let x, y = split n in
      if x = y then sum := !sum + n
    done);
  !sum
;;

let solve2 input =
  let exp = Str.regexp {|^\([0-9]+\)\1+$|}
  and sum = ref 0 in
  parse input
  |> List.iter (fun (a, b) ->
    for n = a to b do
      if Str.string_match exp (string_of_int n) 0 then sum := !sum + n
    done);
  !sum
;;

let%test _ = solve test = 1227775554
let%test _ = solve2 test = 4174379265

let run ?(input = test) () =
  Util.time solve input |> print_int |> print_newline;
  Util.time solve2 input |> print_int |> print_newline
;;
