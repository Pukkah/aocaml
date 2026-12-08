let test = "987654321111111\n811111111111119\n234234234234278\n818181911112111"

let parse input =
  Util.get_lines input
  |> List.map (fun line -> Base.String.to_array line |> Array.map Base.Char.get_digit_exn)
;;

let power_of_bank bank ~n =
  let bank = ref bank
  and power = ref 0 in
  for n = n downto 1 do
    let batteries = Array.sub !bank 0 (Array.length !bank - n + 1) in
    let i = Util.max_idx batteries ~compare:Int.compare |> Option.get in
    power := (!power * 10) + batteries.(i);
    bank := Array.sub !bank (i + 1) (Array.length !bank - (i + 1))
  done;
  !power
;;

let solve input part =
  let n =
    match part with
    | `Part1 -> 2
    | `Part2 -> 12
  in
  parse input |> Base.List.sum (module Base.Int) ~f:(power_of_bank ~n)
;;

let run ?(input = test) () =
  solve input `Part1 |> print_int |> print_newline;
  solve input `Part2 |> print_int |> print_newline
;;
