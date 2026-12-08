let test = "aa bb cc dd ee\naa bb cc dd aa\naa bb cc dd aaa"

module StringSet = Set.Make (String)

let is_valid passphrase =
  let words = String.split_on_char ' ' passphrase in
  let unique = StringSet.of_list words in
  List.length words = StringSet.cardinal unique
;;

let is_more_valid passphrase =
  let words = String.split_on_char ' ' passphrase in
  let unique =
    words
    |> List.map (fun s ->
      s
      |> String.to_seq
      |> List.of_seq
      |> List.sort Char.compare
      |> List.to_seq
      |> String.of_seq)
    |> StringSet.of_list
  in
  List.length words = StringSet.cardinal unique
;;

let run ?(input = test) () =
  input |> Util.get_lines |> List.filter is_valid |> List.length |> print_int;
  print_newline ();
  Util.get_lines input |> List.filter is_more_valid |> List.length |> print_int;
  print_newline ()
;;
