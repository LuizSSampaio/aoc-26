let parse_day_number entry =
  if
    String.starts_with ~prefix:"day" entry
    || String.starts_with ~prefix:"Day" entry
  then
    let rest = String.sub entry 3 (String.length entry - 3) in
    match int_of_string_opt rest with
    | Some n when n >= 1 && n <= 25 -> Some n
    | _ -> None
  else None

let () =
  let days_dir =
    if Array.length Sys.argv > 1 then Sys.argv.(1)
    else (
      prerr_endline "Error: Please provide the path to the 'days' directory.";
      exit 1)
  in
  let day_modules = Array.make 25 None in
  if Sys.file_exists days_dir && Sys.is_directory days_dir then begin
    let entries = Sys.readdir days_dir |> Array.to_list |> List.sort String.compare in
    List.iter
      (fun entry ->
        let full_path = Filename.concat days_dir entry in
        let solution_path = Filename.concat full_path "solution.ml" in
        if Sys.is_directory full_path && Sys.file_exists solution_path then
          match parse_day_number entry with
          | Some n -> day_modules.(n - 1) <- Some entry
          | None -> ())
      entries
  end;
  print_endline "let days : (module Day.S) option array = [|";
  Array.iter
    (function
      | Some m ->
          Printf.printf "\tSome (module Aoc_days.%s.Solution);\n"
            (String.capitalize_ascii m)
      | None -> print_endline "\tNone;")
    day_modules;
  print_endline "|]"
