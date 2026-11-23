(* Decode and budget-callback cost per node. Licence: AGPL-3.0-or-later; see
   README.md. *)

open Itf

let read_file path =
  let channel = open_in_bin path in
  let buffer = Buffer.create 4096 in
  (try
     while true do
       Buffer.add_string buffer (input_line channel);
       Buffer.add_char buffer '\n'
     done
   with End_of_file -> ());
  close_in channel;
  Buffer.contents buffer

let find_line prefix text =
  let lines = String.split_on_char '\n' text in
  let rec loop = function
    | [] -> None
    | line :: rest -> (
        match String.index_opt line ':' with
        | Some at
          when String.trim (String.sub line 0 at) = prefix ->
            Some
              (String.trim
                 (String.sub line (at + 1) (String.length line - at - 1)))
        | _ -> loop rest)
  in
  loop lines

let cpu_model () =
  match find_line "model name" (read_file "/proc/cpuinfo") with
  | Some model -> model
  | None -> "unknown"

let mem_total_kib () =
  match find_line "MemTotal" (read_file "/proc/meminfo") with
  | Some line -> (
      match String.split_on_char ' ' line with
      | kib :: _ -> kib
      | [] -> "unknown")
  | None -> "unknown"

let core_count () =
  let text = read_file "/proc/cpuinfo" in
  let lines = String.split_on_char '\n' text in
  let count =
    List.fold_left
      (fun total line ->
        if
          String.length line > 9
          && String.sub line 0 9 = "processor"
        then total + 1
        else total)
      0 lines
  in
  string_of_int count

let trace_json elements =
  let buffer = Buffer.create (elements * 16) in
  Buffer.add_string buffer "{\"vars\":[\"v\"],\"states\":[{\"#meta\":";
  Buffer.add_string buffer "{\"index\":0},\"v\":[";
  for index = 0 to elements - 1 do
    if index > 0 then Buffer.add_char buffer ',';
    Buffer.add_string buffer "{\"#bigint\":\"0\"}"
  done;
  Buffer.add_string buffer "]}]}";
  Buffer.contents buffer

(* Each element is a {"#bigint":"0"} object: the object node plus its member
   value node. The budget walk visits both. *)
let node_count elements = 2 * elements + 8

let time_reads runs input budget =
  let best = ref infinity in
  for _ = 1 to runs do
    let start = Sys.time () in
    let outcome =
      match budget with
      | None -> Reader.read input
      | Some budget -> Reader.read ~budget input
    in
    let elapsed = Sys.time () -. start in
    (match outcome with
    | Reader.Completed _ -> ()
    | Reader.Refused refusal ->
        failwith ("read refused: " ^ Reader.kind_name refusal.kind)
    | Reader.Stopped _ -> failwith "read stopped");
    if elapsed < !best then best := elapsed
  done;
  !best

let () =
  let elements =
    if Array.length Sys.argv > 1 then int_of_string Sys.argv.(1) else 1_000_000
  in
  let runs =
    if Array.length Sys.argv > 2 then int_of_string Sys.argv.(2) else 5
  in
  let input = trace_json elements in
  let nodes = node_count elements in
  let plain = time_reads runs input None in
  let budget = time_reads runs input (Some (fun _ -> Reader.Continue)) in
  let ns seconds = seconds *. 1e9 /. float_of_int nodes in
  Printf.printf "cpu_model=%s\n" (cpu_model ());
  Printf.printf "cores=%s\n" (core_count ());
  Printf.printf "memory_kib=%s\n" (mem_total_kib ());
  Printf.printf "ocaml=%s\n" Sys.ocaml_version;
  Printf.printf "nodes=%d\n" nodes;
  Printf.printf "runs=%d\n" runs;
  Printf.printf "plain_seconds=%.6f\n" plain;
  Printf.printf "plain_ns_per_node=%.2f\n" (ns plain);
  Printf.printf "budget_seconds=%.6f\n" budget;
  Printf.printf "budget_ns_per_node=%.2f\n" (ns budget);
  Printf.printf "callback_ns_per_node=%.2f\n" (ns (budget -. plain));
  print_endline "RESULT: pass"
