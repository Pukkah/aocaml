let test =
  "0 <-> 2\n1 <-> 1\n2 <-> 0, 3, 4\n3 <-> 2, 4\n4 <-> 2, 3, 6\n5 <-> 6\n6 <-> 4, 5"
;;

module ISet = Set.Make (Int)

let parse input =
  Base.String.split_lines input
  |> List.map (fun s ->
    Base.String.rsplit2_exn ~on:'>' s
    |> snd
    |> String.split_on_char ','
    |> List.map (fun s -> String.trim s |> int_of_string))
  |> Array.of_list
;;

let group entry arr =
  let visited = ref ISet.empty
  and roadmap = ref (ISet.add_seq (List.to_seq arr.(entry)) ISet.empty) in
  while not (ISet.is_empty !roadmap) do
    let candidate = ISet.min_elt !roadmap in
    if ISet.mem candidate !visited
    then roadmap := ISet.remove candidate !roadmap
    else (
      visited := ISet.add candidate !visited;
      roadmap := ISet.add_seq (List.to_seq arr.(candidate)) !roadmap)
  done;
  !visited
;;

let count_groups _arr =
  let count = ref 0
  and remaining = ref (Seq.init (Array.length _arr) (fun i -> i) |> ISet.of_seq) in
  while not (ISet.is_empty !remaining) do
    let entry = ISet.min_elt !remaining in
    remaining := ISet.diff !remaining (group entry _arr);
    incr count
  done;
  !count
;;

let run ?(input = test) () =
  parse input |> group 0 |> ISet.cardinal |> print_int |> print_newline;
  parse input |> count_groups |> print_int |> print_newline
;;
