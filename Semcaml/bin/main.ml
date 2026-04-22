open Semcaml.Synset
open Semcaml.Wsd
open Semcaml.Provider

let print_synset synset =
  let gloss = match synset.gloss with
    | None -> "<no gloss>"
    | Some text -> text
  in
  Printf.printf "%s: [%s] %s\n"
    synset.id
    (String.concat ", " synset.lemmas)
    gloss

let () =
  let target = "bank" in
  let context = ["I"; "sat"; "on"; "the"; "river"; "bank"; "to"; "fish"] in
  print_endline ("Provider: " ^ provider_name ());
  match disambiguate_target target context with
  | None -> print_endline "No synset selected."
  | Some synset ->
      print_endline "Selected synset:";
      print_synset synset
