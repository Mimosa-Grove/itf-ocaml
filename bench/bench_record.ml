(* Record-validation cost: the allocation-only control against the validated
   record constructor, by field width. Licence: AGPL-3.0-or-later; see
   README.md. *)

let fields width =
  List.init width (fun index -> ("f" ^ string_of_int index, Itf.Value.bool true))

(* The pre-validation record path was one allocation and no scan, so
   [Value.list] over the same values is the allocation-only control. *)

let best_of runs f =
  let best = ref infinity in
  for _ = 1 to runs do
    let start = Sys.time () in
    f ();
    let elapsed = Sys.time () -. start in
    if elapsed < !best then best := elapsed
  done;
  !best

let measure width calls =
  let values = fields width in
  let raw = List.map snd values in
  let allocate () = ignore (Itf.Value.list raw) in
  let validate () =
    match Itf.Value.record values with
    | Ok _ -> ()
    | Error error -> failwith (Itf.Value.kind_name error.kind)
  in
  let allocate_time = best_of 5 (fun () -> for _ = 1 to calls do allocate () done) in
  let validate_time = best_of 5 (fun () -> for _ = 1 to calls do validate () done) in
  let per_call seconds = seconds *. 1e9 /. float_of_int calls in
  Printf.printf
    "width=%d calls=%d allocate_ns=%.2f validate_ns=%.2f delta_ns=%.2f\n" width
    calls (per_call allocate_time) (per_call validate_time)
    (per_call validate_time -. per_call allocate_time)

let () =
  List.iter (fun width -> measure width 1_000_000) [ 2; 10; 50 ];
  print_endline "RESULT: pass"
