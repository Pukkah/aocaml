let test = "7 6 4 2 1\n1 2 7 8 9\n9 7 6 2 1\n1 3 2 4 5\n8 6 4 4 1\n1 3 6 7 9"

let parse input =
  Base.String.split_lines input |> List.map (fun line -> Util.parse_numbers line)
;;

let is_safe list =
  let rec aux cond = function
    | a :: (b :: _ as tl) -> if cond a b && abs (a - b) <= 3 then aux cond tl else false
    | _ -> true
  in
  let cond =
    match list with
    | a :: b :: _ when a <> b -> if a > b then Some ( > ) else Some ( < )
    | _ -> None
  in
  match cond with
  | None -> false
  | Some cond -> aux cond list
;;

let is_safe_dampened list =
  let rec aux cond dampened = function
    | a :: (b :: _ as tl) ->
      if cond a b && abs (a - b) <= 3
      then aux cond dampened tl
      else (
        match dampened with
        | true -> false
        | false -> aux cond true (a :: List.tl tl))
    | _ -> true
  in
  match aux ( > ) false list, aux ( < ) false list with
  | true, false | false, true -> true
  | _ -> false
;;

let rec sequence_check nums increasing decreasing =
  match nums with
  | [] | [ _ ] -> true
  | x :: y :: rest ->
    let diff = x - y in
    if diff = 1 || diff = 2 || diff = 3
    then if not decreasing then sequence_check (y :: rest) true decreasing else false
    else if diff = -1 || diff = -2 || diff = -3
    then if not increasing then sequence_check (y :: rest) increasing true else false
    else false
;;

let rec can_remove_one nums prev =
  match nums with
  | [] -> true
  | [ _ ] -> sequence_check prev false false
  | x :: y :: rest ->
    if sequence_check (prev @ (y :: rest)) false false
    then true
    else can_remove_one (y :: rest) (prev @ [ x ])
;;

let run ?(input = test) () =
  parse input |> List.filter is_safe |> List.length |> print_int |> print_newline;
  parse input |> List.filter is_safe_dampened |> List.length |> print_int |> print_newline;
  let nums = parse input in
  let res =
    List.fold_left
      (fun acc report -> acc + if sequence_check report false false then 1 else 0)
      0
      nums
  in
  let res2 =
    List.fold_left
      (fun acc report ->
         acc
         + if sequence_check report false false || can_remove_one report [] then 1 else 0)
      0
      nums
  in
  Printf.printf "\nPart 1: %i\nPart 2: %i\n" res res2
;;
