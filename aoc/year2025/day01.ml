let test = "L68\nL30\nR48\nL5\nR60\nL55\nL1\nL99\nR14\nL82"

let parse input =
  Util.get_lines input
  |> List.map (fun line ->
    Scanf.sscanf line "%c%d" (fun dir n ->
      match dir with
      | 'L' -> ( - ), n
      | 'R' -> ( + ), n
      | _ -> failwith "Invalid direction"))
;;

let wrap n =
  let res = n mod 100 in
  if res < 0 then 100 - abs res else res
;;

let solve1 input =
  parse input
  |> List.fold_left
       (fun (acc, curr) (( +- ), i) ->
          let next = wrap (curr +- i) in
          if next = 0 then acc + 1, next else acc, next)
       (0, 50)
  |> fst
;;

let solve2 input =
  let curr = ref 50
  and count = ref 0 in
  parse input
  |> List.iter (fun (( +- ), i) ->
    if !curr +- i > 99 then count := !count + ((!curr + i) / 100);
    if !curr +- i <= 0
    then count := !count + (((if !curr <> 0 then 100 else 0) + abs (!curr - i)) / 100);
    curr := wrap (!curr +- i));
  !count
;;

let run ?(input = test) () =
  solve1 input |> print_int |> print_newline;
  solve2 input |> print_int |> print_newline
;;
