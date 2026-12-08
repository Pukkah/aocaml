let test = "0\n3\n0\n1\n-3"
let parse input = Util.get_lines input |> List.map int_of_string

let compute ?(part2 = false) instructions =
  let heap = Array.of_list instructions in
  let size = Array.length heap
  and step = ref 0
  and pos = ref 0 in
  while !pos < size do
    incr step;
    let jmp = heap.(!pos) in
    let ( +- ) = if part2 && jmp >= 3 then ( - ) else ( + ) in
    heap.(!pos) <- heap.(!pos) +- 1;
    pos := !pos + jmp
  done;
  !step
;;

let run ?(input = test) () =
  parse input |> compute |> print_int |> print_newline;
  parse input |> compute ~part2:true |> print_int |> print_newline
;;
