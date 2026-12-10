let time f x =
  let t = Unix.gettimeofday () in
  let fx = f x in
  (fx, Unix.gettimeofday () -. t)

let strip_cr s =
  let len = String.length s in
  if len > 0 && s.[len - 1] = '\r' then String.sub s 0 (len - 1) else s

let find_days_dir () =
  if Sys.file_exists "days" && Sys.is_directory "days" then "days"
  else
    let rec search dir =
      let days_path = Filename.concat dir "days" in
      let dune_proj = Filename.concat dir "dune-project" in
      if
        Sys.file_exists dune_proj
        && Sys.file_exists days_path
        && Sys.is_directory days_path
      then days_path
      else
        let parent = Filename.dirname dir in
        if parent = dir then "days" else search parent
    in
    search (Sys.getcwd ())

let day_folder days_dir day_num =
  let padded = Filename.concat days_dir (Printf.sprintf "day%02d" day_num) in
  if Sys.file_exists padded && Sys.is_directory padded then padded
  else
    let unpadded = Filename.concat days_dir (Printf.sprintf "day%d" day_num) in
    if Sys.file_exists unpadded && Sys.is_directory unpadded then unpadded
    else padded

let read_input path =
  In_channel.with_open_text path In_channel.input_lines
  |> List.map strip_cr
  |> String.concat "\n"

let read_expected path part_num =
  if not (Sys.file_exists path) then None
  else
    let lines = In_channel.with_open_text path In_channel.input_lines in
    match List.nth_opt lines (part_num - 1) with
    | None -> None
    | Some line ->
        let trimmed = String.trim line in
        if trimmed = "" then None else Some trimmed

let check_output result expected_opt =
  match expected_opt with
  | None -> (true, "(no expected output)")
  | Some expected ->
      if String.trim result = expected then (true, "✓")
      else (false, Printf.sprintf "✗ (expected: %s)" expected)

let run_part ~days_dir ~example ~prefix day_module day_num part_num =
  let module D = (val day_module : Day.S) in
  let solver = if part_num = 1 then D.part1 else D.part2 in
  let folder = day_folder days_dir day_num in
  let input_name = if example then "input.example.txt" else "input.txt" in
  let output_name = if example then "output.example.txt" else "output.txt" in
  let input_file = Filename.concat folder input_name in
  let output_file = Filename.concat folder output_name in
  try
    let input = read_input input_file in
    let parsed = D.parse_input input in
    let result, duration = time solver parsed in
    let expected_opt = read_expected output_file part_num in
    let ok, status = check_output result expected_opt in
    Printf.printf "%s Part %d ⇒ %-20s (took %.4f ms) %s\n%!" prefix part_num
      result (duration *. 1000.0) status;
    ok
  with exn ->
    Printf.printf "%s Part %d - ERROR: %s\n%!" prefix part_num
      (Printexc.to_string exn);
    false

let print_day_header ~example day_num =
  if example then Printf.printf "Day %d (example)\n%!" day_num
  else Printf.printf "Day %d\n%!" day_num

let run_day ~days_dir ~example day_module day_num =
  print_day_header ~example day_num;
  let ok1 = run_part ~days_dir ~example ~prefix:"├─" day_module day_num 1 in
  let ok2 = run_part ~days_dir ~example ~prefix:"└─" day_module day_num 2 in
  print_newline ();
  ok1 && ok2

let run_part_alone ~days_dir ~example day_module day_num part_num =
  print_day_header ~example day_num;
  run_part ~days_dir ~example ~prefix:"└─" day_module day_num part_num

let run_all_days ~days_dir ~example =
  if Array.for_all Option.is_none Registry.days then begin
    print_endline "No days implemented yet.";
    true
  end
  else
    let all_ok = ref true in
    let (), total_duration =
      time
        (fun () ->
          Array.iteri
            (fun i day_module ->
              let day_num = i + 1 in
              match day_module with
              | Some m ->
                  if not (run_day ~days_dir ~example m day_num) then
                    all_ok := false
              | None -> ())
            Registry.days)
        ()
    in
    Printf.printf "Total time: %.4fs\n%!" total_duration;
    !all_ok

let run args =
  let example = ref false in
  let pos_args = ref [] in
  let usage = "Usage: aoc-26 run [<day>] [<part>] [options]" in
  let rec specs =
    [
      ("-e", Arg.Set example, " Run with example input");
      ("--example", Arg.Set example, " Run with example input");
      ( "-h",
        Arg.Unit
          (fun () ->
            print_string (Arg.usage_string specs usage);
            exit 0),
        " Display this list of options" );
    ]
  in
  let collect_pos_args_fun arg = pos_args := !pos_args @ [ arg ] in
  let current = ref 0 in
  (try Arg.parse_argv ~current args specs collect_pos_args_fun usage with
  | Arg.Help msg ->
      print_string msg;
      exit 0
  | Arg.Bad msg ->
      prerr_string msg;
      exit 2);
  let parse_int label str =
    match int_of_string_opt str with
    | Some n -> n
    | None ->
        Printf.eprintf "Error: <%s> must be an integer, got '%s'\n" label str;
        exit 2
  in
  let total_days = Array.length Registry.days in
  let day_opt, part_opt =
    match !pos_args with
    | [] -> (None, None)
    | [ d ] ->
        let d = parse_int "day" d in
        if d < 1 || d > total_days then begin
          Printf.eprintf "Error: Day must be between 1 and %d.\n" total_days;
          exit 2
        end;
        (Some d, None)
    | [ d; p ] ->
        let d = parse_int "day" d in
        let p = parse_int "part" p in
        if d < 1 || d > total_days then begin
          Printf.eprintf "Error: Day must be between 1 and %d.\n" total_days;
          exit 2
        end;
        if p <> 1 && p <> 2 then begin
          prerr_endline "Error: Part must be 1 or 2.";
          exit 2
        end;
        (Some d, Some p)
    | _ ->
        prerr_endline "Error: too many positional arguments.\n";
        Arg.usage specs usage;
        exit 2
  in
  let days_dir = find_days_dir () in
  let example = !example in
  let ok =
    match (day_opt, part_opt) with
    | None, None -> run_all_days ~days_dir ~example
    | Some d, None -> (
        match Registry.days.(d - 1) with
        | Some m -> run_day ~days_dir ~example m d
        | None ->
            Printf.eprintf "Error: Day %d is not implemented yet.\n" d;
            exit 1)
    | Some d, Some p -> (
        match Registry.days.(d - 1) with
        | Some m -> run_part_alone ~days_dir ~example m d p
        | None ->
            Printf.eprintf "Error: Day %d is not implemented yet.\n" d;
            exit 1)
    | None, Some _ -> assert false
  in
  if not ok then exit 1

let () =
  if Array.length Sys.argv < 2 then begin
    prerr_endline "Usage: aoc-26 <run> [options]";
    exit 1
  end;
  let sub_cmd = Sys.argv.(1) in
  let sub_args = Array.sub Sys.argv 1 (Array.length Sys.argv - 1) in
  match sub_cmd with
  | "run" -> run sub_args
  | "-h" | "--help" | "-help" ->
      print_endline "Usage: aoc-26 <run> [options]";
      exit 0
  | cmd ->
      Printf.eprintf "Unknown subcommand: %s\n" cmd;
      exit 1
