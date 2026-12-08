let test =
  "..@@.@@@@.\n\
   @@@.@.@.@@\n\
   @@@@@.@.@@\n\
   @.@@@@..@.\n\
   @@.@@@@.@@\n\
   .@@@@@@@.@\n\
   .@.@.@.@@@\n\
   @.@@@.@@@@\n\
   .@@@@@@@@.\n\
   @.@.@@@.@."
;;

let parse input =
  Base.String.split_lines input |> List.map Base.String.to_array |> Array.of_list
;;

let directions = [ -1, -1; -1, 0; -1, 1; 0, -1; 0, 1; 1, -1; 1, 0; 1, 1 ]

let solve input =
  let sum = ref 0
  and grid = parse input in
  let h = Array.length grid
  and w = Array.length grid.(0) in
  for y = 0 to h - 1 do
    for x = 0 to w - 1 do
      if grid.(y).(x) = '@'
      then (
        let rolls = ref 0 in
        List.iter
          (fun (dy, dx) ->
             let ny, nx = y + dy, x + dx in
             if ny >= 0 && ny < h && nx >= 0 && nx < w && grid.(ny).(nx) = '@'
             then incr rolls)
          directions;
        if !rolls < 4 then incr sum)
    done
  done;
  !sum
;;

let solve2 input =
  let grid = parse input in
  let h = Array.length grid
  and w = Array.length grid.(0) in
  let rec aux acc =
    let sum = ref 0 in
    for y = 0 to h - 1 do
      for x = 0 to w - 1 do
        if grid.(y).(x) = '@'
        then (
          let rolls = ref 0 in
          List.iter
            (fun (dy, dx) ->
               let ny, nx = y + dy, x + dx in
               if ny >= 0 && ny < h && nx >= 0 && nx < w && grid.(ny).(nx) = '@'
               then incr rolls)
            directions;
          if !rolls < 4
          then (
            incr sum;
            grid.(y).(x) <- '.'))
      done
    done;
    if !sum = 0 then acc else aux (acc + !sum)
  in
  aux 0
;;

let run ?(input = test) () =
  solve input |> print_int |> print_newline;
  solve2 input |> print_int |> print_newline
;;
