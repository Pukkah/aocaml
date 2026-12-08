let test = "3-5\n10-14\n16-20\n12-18\n\n1\n5\n8\n11\n17\n32"
let safe list n = List.find_opt (fun (x, y) -> n >= x && n <= y) list

let parse input =
  let rec aux acc = function
    | "" :: rest -> acc, List.map int_of_string rest
    | hd :: tl ->
      let x, y =
        String.split_on_char '-' hd
        |> List.map int_of_string
        |> function
        | [ a; b ] -> a, b
        | _ -> failwith "Invalid range"
      in
      aux ((x, y) :: acc) tl
    | [] -> failwith "No queries found"
  in
  aux [] (Util.get_lines input)
;;

let solve1 input =
  let ranges, queries = parse input in
  let filtered =
    List.filter_map
      (fun n ->
         match safe ranges n with
         | None -> None
         | Some _ -> Some n)
      queries
  in
  List.length filtered
;;

module IntSet = Set.Make (Int)

let solve2 input =
  let ranges, _ = parse input in
  let set = ref IntSet.empty in
  List.iter
    (fun (x, y) ->
       for n = x to y do
         set := IntSet.add n !set
       done)
    ranges;
  IntSet.cardinal !set
;;

let run ?(input = test) () =
  solve1 input |> print_int |> print_newline;
  solve2 input |> print_int |> print_newline
;;
