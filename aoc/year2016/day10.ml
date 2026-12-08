let test =
  {|value 5 goes to bot 2
bot 2 gives low to bot 1 and high to bot 0
value 3 goes to bot 1
bot 1 gives low to output 1 and high to bot 0
bot 0 gives low to output 2 and high to output 0
value 2 goes to bot 2|}
;;

type dest =
  | Bot of int
  | Output of int

let make_dest s id =
  match s with
  | "bot" -> Some (Bot id)
  | "output" -> Some (Output id)
  | _ -> failwith "invalid dest"
;;

type bot =
  { holds : int option
  ; low_to : dest option
  ; high_to : dest option
  }

module IntMap = Map.Make (Int)

let parse s =
  let start = ref (0, 0)
  and bots = ref IntMap.empty in
  Util.get_lines s
  |> List.iter (fun line ->
    let _ =
      Scanf.sscanf_opt line "value %d goes to bot %d" (fun v b ->
        match IntMap.find_opt b !bots with
        | Some bot ->
          if Option.is_some bot.holds
          then start := b, v
          else bots := IntMap.add b { bot with holds = Some v } !bots
        | None ->
          bots := IntMap.add b { holds = Some v; low_to = None; high_to = None } !bots)
    and _ =
      Scanf.sscanf_opt
        line
        "bot %d gives low to %s %d and high to %s %d"
        (fun b ldt lid hdt hid ->
           let low_to, high_to = make_dest ldt lid, make_dest hdt hid in
           match IntMap.find_opt b !bots with
           | Some bot -> bots := IntMap.add b { bot with low_to; high_to } !bots
           | None -> bots := IntMap.add b { holds = None; low_to; high_to } !bots)
    in
    ());
  !bots, !start
;;

let solve s =
  let bots, (start_bot, start_value) = parse s in
  let bots = ref bots
  and res = ref 1 in
  let rec give dest value =
    match dest with
    | Output n -> if n < 3 then res := !res * value
    | Bot b ->
      let bot = IntMap.find b !bots in
      (match bot.holds with
       | None -> bots := IntMap.add b { bot with holds = Some value } !bots
       | Some v ->
         let low, high = if v < value then v, value else value, v in
         if low = 17 && high = 61
         then Printf.printf "Bot %d is responsible for comparing 17 and 61\n" b;
         bots := IntMap.add b { bot with holds = None } !bots;
         give (Option.get bot.low_to) low;
         give (Option.get bot.high_to) high)
  in
  give (Bot start_bot) start_value;
  Printf.printf "Part 2: %d\n" !res
;;

let run ?(input = test) () = solve input
