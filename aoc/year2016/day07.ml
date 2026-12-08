let parse input = Util.get_lines input

let supports_TLS ip =
  let rec skip_hypernet = function
    | [] -> false, []
    | ']' :: tl -> false, tl
    | a :: b :: c :: d :: tl when a = d && b = c && a <> b -> true, tl
    | _ :: tl -> skip_hypernet tl
  in
  let rec has_abba found = function
    | [] -> found
    | '[' :: tl ->
      let abba, tl' = skip_hypernet tl in
      if abba then false else has_abba found tl'
    | a :: (b :: c :: d :: _ as tl) when a = d && b = c && a <> b -> has_abba true tl
    | _ :: tl -> has_abba found tl
  in
  has_abba false (String.to_seq ip |> List.of_seq)
;;

let supports_SSL ip =
  let abas = ref [] in
  let babs = ref [] in
  let rec process_hypernet = function
    | [] -> []
    | ']' :: tl -> tl
    | a :: (b :: c :: _ as tl) when a = c && a <> b ->
      babs := (b, a) :: !babs;
      process_hypernet tl
    | _ :: tl -> process_hypernet tl
  in
  let rec process_supernet = function
    | [] -> ()
    | '[' :: tl -> process_hypernet tl |> process_supernet
    | a :: (b :: c :: _ as tl) when a = c && a <> b ->
      abas := (a, b) :: !abas;
      process_supernet tl
    | _ :: tl -> process_supernet tl
  in
  process_supernet (String.to_seq ip |> List.of_seq);
  List.exists (fun x -> List.exists (( = ) x) !babs) !abas
;;

(* Solvers *)
let part1 input = parse input |> List.filter supports_TLS |> List.length
let part2 input = parse input |> List.filter supports_SSL |> List.length

(* Tests *)
let test1 = "abba[mnop]qrst\nabcd[bddb]xyyx\naaaa[qwer]tyui\nioxxoj[asdfgh]zxcvbn"
let%test _ = part1 test1 = 2
let test2 = "aba[bab]xyz\nxyx[xyx]xyx\naaa[kek]eke\nzazbz[bzb]cdb"
let%test _ = part2 test2 = 3

let run ?input () =
  let input1, input2 =
    match input with
    | Some s -> s, s
    | None -> test1, test2
  in
  part1 input1 |> print_int;
  print_newline ();
  part2 input2 |> print_int;
  print_newline ()
;;
