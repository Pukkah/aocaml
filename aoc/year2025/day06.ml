let test = "123 328  51 64 \n 45 64  387 23 \n  6 98  215 314\n*   +   *   +  "

let parse input =
  let raw =
    Base.String.split_lines input
    |> List.map (fun line ->
      Base.String.split ~on:' ' line |> List.filter (fun s -> s <> "") |> Array.of_list)
    |> Array.of_list
  in
  let numbers =
    Array.sub raw 0 (Array.length raw - 1) |> Array.map (Array.map int_of_string)
  in
  let ops = Array.get raw (Array.length raw - 1) in
  numbers, ops
;;

let solve input =
  let numbers, ops = parse input in
  Array.mapi
    (fun i op ->
       match op with
       | "+" -> Array.fold_left ( + ) 0 (Array.map (fun row -> row.(i)) numbers)
       | "*" -> Array.fold_left ( * ) 1 (Array.map (fun row -> row.(i)) numbers)
       | _ -> failwith "Unknown operator")
    ops
  |> Array.fold_left ( + ) 0
;;

let run ?(input = test) () = solve input |> print_int |> print_newline
