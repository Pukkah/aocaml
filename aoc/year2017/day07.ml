let test =
  "pbga (66)\n\
   xhth (57)\n\
   ebii (61)\n\
   havc (66)\n\
   ktlj (57)\n\
   fwft (72) -> ktlj, cntj, xhth\n\
   qoyq (66)\n\
   padx (45) -> pbga, havc, qoyq\n\
   tknk (41) -> ugml, padx, fwft\n\
   jptl (61)\n\
   ugml (68) -> gyxo, ebii, jptl\n\
   gyxo (61)\n\
   cntj (57)"
;;

module SSet = Set.Make (String)

let get_root input =
  let names, mentioned =
    Util.get_lines input
    |> List.map (fun s ->
      let name, rest = Base.String.lsplit2_exn ~on:' ' s in
      let mentioned =
        if String.contains rest '>'
        then
          Base.String.rsplit2_exn ~on:'>' rest
          |> snd
          |> String.split_on_char ','
          |> List.map String.trim
        else []
      in
      name, mentioned)
    |> List.split
  in
  let names = SSet.of_list names
  and mentioned = List.flatten mentioned |> SSet.of_list in
  SSet.diff names mentioned |> SSet.to_list |> List.hd
;;

let run ?(input = test) () = get_root input |> print_endline
