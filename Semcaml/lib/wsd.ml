open Synset
open Provider

module StringSet = Set.Make(String)

let normalize token =
  let lower = String.lowercase_ascii token in
  let replace_punct c =
    match c with
    | 'a' .. 'z' | '0' .. '9' -> c
    | _ -> ' '
  in
  String.map replace_punct lower

let tokenize text =
  text
  |> normalize
  |> String.split_on_char ' '
  |> List.filter (fun token -> token <> "")

let token_set tokens =
  tokens
  |> List.fold_left (fun acc token -> StringSet.add token acc) StringSet.empty

let score_synset context synset =
  let context_tokens =
    context
    |> String.concat " "
    |> tokenize
  in
  let gloss_tokens =
    match synset.gloss with
    | None -> []
    | Some gloss -> tokenize gloss
  in
  let lemma_tokens = List.map normalize synset.lemmas in
  let context_set = token_set context_tokens in
  let match_count tokens =
    List.fold_left
      (fun acc token -> if StringSet.mem token context_set then acc + 1 else acc)
      0
      tokens
  in
  match_count lemma_tokens + match_count gloss_tokens

let best_synset context candidates =
  let best =
    candidates
    |> List.map (fun syn -> (score_synset context syn, syn))
    |> List.fold_left
         (fun best current ->
           match best with
           | None -> Some current
           | Some (best_score, _) ->
             let current_score, _ = current in
             if current_score > best_score then Some current else best)
         None
  in
  match best with
  | Some (score, syn) when score > 0 -> Some syn
  | _ -> None

let disambiguate request =
  best_synset request.context request.candidates

let disambiguate_target target context =
  best_synset context (candidate_synsets target)
