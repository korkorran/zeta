open Zf
open Repr
open State

let evalTokens
  (head : Feature.feature)
  ({tokenStacks = stacks; _} as ongoingState : ongoingState)
  (applicableOptionsAnchors : string list)
  : ongoingState list =
  (* the first option of the applicable anchors matching the head of the entry *)
  let evalOptions () =
    applicableOptionsAnchors
    |> List.concat_map (Option.getOptionsFromAnchor head)
    |> List.find_map (fun opt -> Option.evalOption opt ongoingState)
  in
  (* the command token [hc] is consumed without consuming any entry token *)
  let skip hc restCommand =
    [{ongoingState with tokenStacks = {stacks with evaluatedCommand = stacks.evaluatedCommand @ [hc]; restCommand}}]
  in
  match stacks.restEntry, stacks.restCommand with
  | [], [] -> [{ongoingState with case = Success}]
  | [], (FeaturePath.Token.Anchor _ as hc) :: tc -> skip hc tc
  | [], FeaturePath.Token.ArgumentLocation _ :: _ -> Argument.evalArgument head.args ongoingState
  | [], hc :: _ -> [{ongoingState with case = Incomplete hc}]
  | he :: _, [] ->
    begin match evalOptions () with
    | Some state -> [state]
    | None -> [{ongoingState with case = Overflow he}]
    end
  | he :: te, hc :: tc ->
    match evalOptions (), hc with
    | Some state, _ -> [state]
    | None, FeaturePath.Token.Directive d when he = d ->
      [{ongoingState with tokenStacks = {
        evaluatedEntry = he :: stacks.evaluatedEntry;
        evaluatedLength = stacks.evaluatedLength + 1;
        restEntry = te;
        evaluatedCommand = stacks.evaluatedCommand @ [hc];
        restCommand = tc;
      }}]
    | None, FeaturePath.Token.Directive _ -> [{ongoingState with case = Unmatched hc}]
    | None, FeaturePath.Token.Anchor _ -> skip hc tc
    | None, FeaturePath.Token.ArgumentLocation _ -> Argument.evalArgument head.args ongoingState


type result = Success of Configuration.configuration 
  | Unmatched of FeaturePath.Token.t
  | Incomplete of FeaturePath.Token.t 
  | Overflow of string 
[@@deriving show]


(* puts back in order the values of the lists of [configuration], stored in reverse order during
   the evaluation (list arguments and repeatable options) *)
let reverseLists (configuration : Configuration.configuration) : Configuration.configuration =
  let reverse (Typeformat.Value (typeformat, value)) =
    match typeformat with
    | Typeformat.TList _ -> Typeformat.Value (typeformat, List.rev value)
    | _ -> Typeformat.Value (typeformat, value)
  in
  { options = StringMap.map reverse configuration.options;
    args = StringMap.map reverse configuration.args }

let evalFeature (entry:string list) (head:Feature.feature) : result =
  let path = head.path in
  (* depth-first exploration, with an explicit stack of the states to explore: the final states
     come in the order of the exploration, and the recursion is terminal, so that its cost does
     not depend on the depth of the exploration *)
  let rec aux (toExplore : ongoingState list) (finals : ongoingState list) : ongoingState list =
    match toExplore with
    | [] -> List.rev finals
    | ({case = Ongoing; _} as currentState) :: rest ->
      let anchors = Anchor.getApplicableAnchors
        head.anchors
        currentState.tokenStacks.evaluatedCommand
        currentState.tokenStacks.restCommand in
      (* at most three next states: the concatenation takes constant time *)
      aux (evalTokens head currentState anchors @ rest) finals
    | finalState :: rest -> aux rest (finalState :: finals)
  in
  let initState = { case= Ongoing;
       configuration = {Configuration.options=StringMap.empty;args=StringMap.empty};
       tokenStacks ={
        evaluatedEntry = [];
        evaluatedLength = 0;
        restEntry = entry;
        evaluatedCommand = [];
        restCommand = path;
      }} in
  let results = aux [initState] [] 
  in
  (* List.iter (fun r -> Printf.printf "Final result: %s\n" (show_ongoingState r)) results; *)
  let getSuccessfullOrLongestElement (lst: ongoingState list) =
    let success = List.find_opt (fun (r:ongoingState) -> match r.case with Success -> true | _ -> false) lst in
    match success with
    | Some s -> s
    | None -> List.fold_left (fun acc (r) -> if compare_ongoingState r acc > 0 then r else acc) initState lst
  in
  let finalResult = getSuccessfullOrLongestElement results in
  match finalResult.case with
  | Success -> Success (reverseLists finalResult.configuration)
  | Unmatched x -> Unmatched x
  | Incomplete x -> Incomplete x
  | Overflow x -> Overflow x
  | Ongoing -> Overflow "Evaluation did not finish, this should not happen"