(* Decode and budget-callback cost per node over the eleven-form tree.
   Wall time, one cold run discarded, best of five with the measured band.
   Licence: AGPL-3.0-or-later; see README.md. *)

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
        | Some at when String.trim (String.sub line 0 at) = prefix ->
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
        if String.length line > 9 && String.sub line 0 9 = "processor" then
          total + 1
        else total)
      0 lines
  in
  string_of_int count

(* Every cluster carries the eleven ITF forms: bool, string, bigint, list,
   tuple, set, map, record, variant, unit and unserializable. *)
let cluster =
  {|[true,"text",{"#bigint":"0"},[true,false],{"#tup":[true]},{"#set":[true]},{"#map":[[{"#bigint":"0"},true]]},{"a":true},{"tag":"Some","value":true},{"tag":"UNIT"},{"#unserializable":"x"}]|}

let trace_json elements =
  let buffer = Buffer.create ((elements * String.length cluster) + 128) in
  Buffer.add_string buffer
    {|{"vars":["v"],"states":[{"#meta":{"index":0},"v":[|};
  for index = 0 to elements - 1 do
    if index > 0 then Buffer.add_char buffer ',';
    Buffer.add_string buffer cluster
  done;
  Buffer.add_string buffer "]}]}";
  Buffer.contents buffer

let rec count_nodes (node : Json_ast.t) =
  1
  +
  match node.Json_ast.node with
  | Json_ast.Object members ->
      List.fold_left
        (fun total (member : Json_ast.member) ->
          total + count_nodes member.Json_ast.value)
        0 members
  | Json_ast.Array items ->
      List.fold_left (fun total item -> total + count_nodes item) 0 items
  | _ -> 0

let node_count input =
  match Json.parse input with
  | Json.Completed tree -> count_nodes tree
  | Json.Refused error ->
      failwith (Printf.sprintf "fixture parse refused at %d" error.offset)
  | Json.Stopped visit ->
      failwith (Printf.sprintf "fixture parse stopped at %d" visit.count)

let time_once f =
  let start = Unix.gettimeofday () in
  let outcome = f () in
  let elapsed = Unix.gettimeofday () -. start in
  (elapsed, outcome)

let check_outcome (outcome : (Reader.trace, Reader.refusal) Reader.outcome) =
  match outcome with
  | Reader.Completed _ -> ()
  | Reader.Refused refusal ->
      failwith ("read refused: " ^ Reader.kind_name refusal.kind)
  | Reader.Stopped _ -> failwith "read stopped"

(* One cold run, then five measured runs. The summary reads only the measured
   runs; the cold run stays visible and excluded. *)
let summarise samples =
  match samples with
  | [] -> invalid_arg "summarise: no samples"
  | cold :: measured ->
      let best = List.fold_left min infinity measured in
      let low = List.fold_left min infinity measured in
      let high = List.fold_left max neg_infinity measured in
      (cold, best, low, high)

let samples runs f =
  let cold, outcome = time_once f in
  check_outcome outcome;
  let measured =
    List.init runs (fun _ ->
        let elapsed, outcome = time_once f in
        check_outcome outcome;
        elapsed)
  in
  summarise (cold :: measured)

let self_check () =
  let calls = ref 0 in
  let trace =
    match Reader.make_trace ~vars:[] ~states:[] () with
    | Ok trace -> trace
    | Error _ -> failwith "empty trace"
  in
  let _ =
    samples 2 (fun () ->
        incr calls;
        Reader.Completed trace)
  in
  if !calls <> 3 then
    failwith
      (Printf.sprintf "samples ran %d times for 2 measured runs (expected 3)"
         !calls);
  let cold, best, low, high = summarise [ 5.0; 3.0; 1.0; 2.0; 4.0; 6.0 ] in
  if cold <> 5.0 then failwith "the cold sample is not visible";
  if best <> 1.0 then failwith "the best excludes the cold run";
  if low <> 1.0 then failwith "the band low is wrong";
  if high <> 6.0 then failwith "the band high is wrong";
  Printf.printf "cold_seconds=%.6f\n" cold;
  Printf.printf "best_seconds=%.6f\n" best;
  Printf.printf "band_seconds=%.6f..%.6f\n" low high;
  print_endline "PASS bench: cold run visible and excluded";
  print_endline "RESULT: pass"

let measure label elements runs =
  let input = trace_json elements in
  let nodes = node_count input in
  let plain = samples runs (fun () -> Reader.read input) in
  let budgeted =
    samples runs (fun () ->
        Reader.read ~budget:(fun _ -> Reader.Continue) input)
  in
  let ns seconds = seconds *. 1e9 /. float_of_int nodes in
  let cold, best, low, high = plain in
  let budget_cold, budget_best, budget_low, budget_high = budgeted in
  Printf.printf "%s_input_bytes=%d\n" label (String.length input);
  Printf.printf "%s_nodes=%d\n" label nodes;
  Printf.printf "%s_runs=%d\n" label runs;
  Printf.printf "%s_cold_seconds=%.6f\n" label cold;
  Printf.printf "%s_seconds=%.6f\n" label best;
  Printf.printf "%s_ns_per_node=%.2f\n" label (ns best);
  Printf.printf "%s_band_seconds=%.6f..%.6f\n" label low high;
  Printf.printf "%s_band_spread_seconds=%.6f\n" label (high -. low);
  Printf.printf "budget_cold_seconds=%.6f\n" budget_cold;
  Printf.printf "budget_seconds=%.6f\n" budget_best;
  Printf.printf "budget_ns_per_node=%.2f\n" (ns budget_best);
  Printf.printf "budget_band_seconds=%.6f..%.6f\n" budget_low budget_high;
  Printf.printf "callback_ns_per_node=%.2f\n" (ns (budget_best -. best))

let () =
  if Array.length Sys.argv > 1 && Sys.argv.(1) = "--self-check" then
    self_check ()
  else
    let elements =
      if Array.length Sys.argv > 1 then int_of_string Sys.argv.(1) else 50_000
    in
    let runs =
      if Array.length Sys.argv > 2 then int_of_string Sys.argv.(2) else 5
    in
    measure "plain" elements runs;
    Printf.printf "cpu_model=%s\n" (cpu_model ());
    Printf.printf "cores=%s\n" (core_count ());
    Printf.printf "memory_kib=%s\n" (mem_total_kib ());
    Printf.printf "ocaml=%s\n" Sys.ocaml_version;
    Printf.printf "timer=unix.gettimeofday\n";
    Printf.printf "fixture=eleven-form-tree\n";
    print_endline "RESULT: pass"
