let run args =
  let example = ref false in
  let pos_args = ref [] in
  let specs =
    [ ("-e", Arg.Set example, " Run with example input")
    ; ("--example", Arg.Set example, " Run with example input") ]
  in
  let current = ref 0 in
  let usage = "Usage: aoc-26 run [<day>] [<part>] [options]" in
  let collect_pos_args_fun arg = pos_args := !pos_args @ [arg] in
  let current = ref 0 in
  ( try Arg.parse_argv ~current args specs collect_pos_args_fun usage with
  | Arg.Help msg ->
      print_string msg ; exit 0
  | Arg.Bad msg ->
      prerr_string msg ; exit 2 ) ;
  let parse_int label str =
    match int_of_string_opt str with
    | Some n ->
        n
    | None ->
        Printf.eprintf "Error: <%s> must be an integer, got '%s'\n" label str ;
        exit 2
  in
  let day, part =
    match !pos_args with
    | [] ->
        (None, None)
    | [d] ->
        (Some (parse_int "day" d), None)
    | [d; p] ->
        (Some (parse_int "day" d), Some (parse_int "part" p))
    | _ ->
        prerr_endline "Error: too many positional arguments.\n" ;
        Arg.usage specs usage ;
        exit 2
  in
  ()

let () =
  if Array.length Sys.argv < 2 then (
    prerr_endline "Usage: aoc-26 <run> [options]" ;
    exit 1 ) ;
  let sub_cmd = Sys.argv.(1) in
  let sub_args = Array.sub Sys.argv 1 (Array.length Sys.argv - 1) in
  match sub_cmd with
  | "run" ->
      run sub_args
  | cmd ->
      Printf.eprintf "Unknow subcommand: %s\n" cmd ;
      exit 1
