(* Benchmark of the evaluation of the entry [mv f1 ... fN d] against the
   feature [move_or_rename] of the registry.

   For each N, it reports:
   - the number of states expanded by the exploration (states whose case is
     [Ongoing]), and the number of final states and of successes;
   - the time taken by [EvalFeature.evalFeature], the best of several runs.

   Usage: dune exec bench/bench_mv.exe -- [N ...]
   (default: 10 100 1000 2000 4000) *)

open Zf
open Zeta
open State

let feature =
  StringMap.find "move_or_rename" (StringMap.find "mv" Registry.Index.registry).Command.features

let entry n = "mv" :: List.init n (fun i -> Printf.sprintf "f%d" (i + 1)) @ ["d"]

let initState entry : ongoingState = {
  case = Ongoing;
  configuration = { Repr.Configuration.options = StringMap.empty; args = StringMap.empty };
  tokenStacks = { evaluatedEntry = []; evaluatedLength = 0; restEntry = entry; evaluatedCommand = []; restCommand = feature.path };
}

(* the exploration of [EvalFeature.evalFeature], counting the expanded states;
   returns the number of expanded states and the final states *)
let explore entry =
  let expanded = ref 0 in
  let rec aux toExplore finals =
    match toExplore with
    | [] -> List.rev finals
    | ({case = Ongoing; _} as state : ongoingState) :: rest ->
      incr expanded;
      let anchors = Anchor.getApplicableAnchors feature.anchors
          state.tokenStacks.evaluatedCommand state.tokenStacks.restCommand in
      aux (EvalFeature.evalTokens feature state anchors @ rest) finals
    | state :: rest -> aux rest (state :: finals)
  in
  let finals = aux [initState entry] [] in
  !expanded, finals

(* the best time of [runs] evaluations of [entry] *)
let time ?(runs = 5) entry =
  List.init runs (fun _ ->
    let t0 = Sys.time () in
    ignore (Sys.opaque_identity (EvalFeature.evalFeature entry feature));
    Sys.time () -. t0)
  |> List.fold_left min infinity

let bench n =
  let entry = entry n in
  let expanded, finals = explore entry in
  let successes = List.length (List.filter (fun (s : ongoingState) -> s.case = Success) finals) in
  let ok = match EvalFeature.evalFeature entry feature with EvalFeature.Success _ -> "yes" | _ -> "no" in
  Printf.printf "%6d %10d %7d %10d %8s %10.4f\n%!"
    n expanded (List.length finals) successes ok (time entry)

let () =
  let ns = match List.tl (Array.to_list Sys.argv) with
    | [] -> [10; 100; 1000; 2000; 4000]
    | args -> List.map int_of_string args
  in
  Printf.printf "entry: mv f1 ... fN d (feature move_or_rename)\n";
  Printf.printf "%6s %10s %7s %10s %8s %10s\n" "N" "expanded" "finals" "successes" "success" "time (s)";
  List.iter bench ns
