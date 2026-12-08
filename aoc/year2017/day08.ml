let test = "b inc 5 if a > 1\na inc 1 if b < 5\nc dec -10 if a >= 1\nc inc -20 if c == 10"

type instruction =
  { register : string
  ; action : int -> int -> int
  ; value : int
  ; cond_reg : string
  ; cond : int -> int -> bool
  ; cond_val : int
  }

let parse input =
  Base.String.split_lines input
  |> List.map (fun s ->
    match String.split_on_char ' ' s with
    | [ r; a; v; _; cr; c; cv ] ->
      { register = r
      ; action =
          (match a with
           | "inc" -> ( + )
           | "dec" -> ( - )
           | _ -> failwith "invalid input")
      ; value = int_of_string v
      ; cond_reg = cr
      ; cond =
          (match c with
           | "==" -> ( = )
           | "!=" -> ( <> )
           | ">" -> ( > )
           | "<" -> ( < )
           | ">=" -> ( >= )
           | "<=" -> ( <= )
           | _ -> failwith "invalid input")
      ; cond_val = int_of_string cv
      }
    | _ -> failwith "invalid input")
;;

let compute instructions =
  let registers = Hashtbl.create 1000
  and max_val = ref 0 in
  let get_val reg = if Hashtbl.mem registers reg then Hashtbl.find registers reg else 0 in
  List.iter
    (fun { register; action; value; cond_reg; cond; cond_val } ->
       if cond (get_val cond_reg) cond_val
       then (
         let new_val = action (get_val register) value in
         Hashtbl.replace registers register new_val;
         max_val := max !max_val new_val))
    instructions;
  ( Hashtbl.to_seq_values registers
    |> List.of_seq
    |> List.sort ( - )
    |> List.rev
    |> List.hd
  , !max_val )
;;

let run ?(input = test) () =
  let max_end, max_running = parse input |> compute in
  print_int max_end;
  print_newline ();
  print_int max_running;
  print_newline ()
;;
