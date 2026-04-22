open Synset

module Yo = Yojson.Safe
module U = Yojson.Safe.Util
module Cohttp = Cohttp
module Client = Cohttp_lwt_unix.Client

let provider_name () = "BabelNet"
let default_api_url = "https://babelnet.io/v6"
let dotenv_path = Filename.concat (Sys.getcwd ()) ".env"
let env_key = "BABELNET_API_KEY"
let env_url = "BABELNET_API_URL"

let string_opt_of_json field json =
  match U.(json |> member field) with
  | `String s -> Some s
  | _ -> None

let load_dotenv path =
  let lines =
    let chan = open_in path in
    let rec loop acc =
      match input_line chan with
      | line -> loop (line :: acc)
      | exception End_of_file -> close_in chan; List.rev acc
    in
    loop []
  in
  List.iter
    (fun line ->
      let line = String.trim line in
      let is_comment =
        String.length line >= 1 && String.sub line 0 1 = "#"
      in
      if line <> "" && not is_comment then
        match String.index_opt line '=' with
        | Some idx ->
          let key = String.trim (String.sub line 0 idx) in
          let value = String.trim (String.sub line (idx + 1) (String.length line - idx - 1)) in
          if key <> "" && value <> "" then ignore (Unix.putenv key value)
        | None -> ()
      else
        ())
    lines

let ensure_dotenv () =
  if Sys.getenv_opt env_key |> Option.is_none then
    if Sys.file_exists dotenv_path then load_dotenv dotenv_path
    else ()

let api_key () =
  ensure_dotenv ();
  match Sys.getenv_opt env_key with
  | Some key -> key
  | None -> failwith "BABELNET_API_KEY is not set in environment or .env"

let api_url () =
  match Sys.getenv_opt env_url with
  | Some url -> url
  | None -> default_api_url

let make_uri path params =
  let uri = Uri.of_string (api_url () ^ "/" ^ path) in
  List.fold_left (fun acc (k, v) -> Uri.add_query_param' acc (k, v)) uri params

let fetch_json uri =
  let headers = Cohttp.Header.init_with "Accept" "application/json" in
  let response =
    Lwt_main.run
      (let open Lwt.Infix in
       Client.get ~headers uri >>= fun (resp, body) ->
       let status = Cohttp.Response.status resp in
       Cohttp_lwt.Body.to_string body >>= fun body_text ->
       if Cohttp.Code.code_of_status status = 200 then
         Lwt.return (Yo.from_string body_text)
       else (
         prerr_endline ("BabelNet HTTP error " ^ string_of_int (Cohttp.Code.code_of_status status));
         prerr_endline body_text;
         Lwt.fail_with (Printf.sprintf "BabelNet request failed: %s" body_text)))
  in
  response

let id_of_item json =
  match string_opt_of_json "id" json with
  | Some id -> id
  | None -> (
      match string_opt_of_json "synsetID" json with
      | Some id -> id
      | None -> "")

let get_synset_ids target =
  let uri =
    make_uri
      "getSynsetIds"
      [ ("lemma", target); ("searchLang", "EN"); ("key", api_key ()) ]
  in
  try
    fetch_json uri
    |> U.to_list
    |> List.filter_map (fun item ->
           let id = id_of_item item in
           if id = "" then None else Some id)
  with _ -> []

let part_of_speech json =
  match string_opt_of_json "partOfSpeech" json with
  | Some pos -> pos
  | None -> (
      match string_opt_of_json "pos" json with
      | Some p -> p
      | None -> "noun")

let synset_id_of_json json =
  U.(json |> member "senses" |> to_list)
  |> List.filter_map (fun sense ->
         match U.(sense |> member "properties" |> member "synsetID" |> member "id") with
         | `String s -> Some s
         | _ -> None)
  |> function
  | first :: _ -> first
  | [] -> ""

let lemma_of_sense sense =
  match U.(sense |> member "properties" |> member "lemma" |> member "lemma") with
  | `String s -> Some s
  | _ -> None

let parse_babelnet_synset json =
  let id = synset_id_of_json json in
  let lemmas =
    U.(json |> member "senses" |> to_list)
    |> List.filter_map lemma_of_sense
  in
  let pos = part_of_speech json |> String.lowercase_ascii |> function
    | "noun" -> Noun
    | "verb" -> Verb
    | "adj" | "adjective" -> Adj
    | "adv" | "adverb" -> Adv
    | _ -> Noun
  in
  let gloss_list =
    U.(json |> member "glosses" |> to_list)
    |> List.filter_map (fun gloss ->
           match U.(gloss |> member "gloss") with
           | `String s -> Some s
           | _ -> None)
  in
  let gloss =
    match gloss_list with
    | first :: _ -> Some first
    | [] -> None
  in
  { id; lemmas; pos; gloss }

let fetch_synset id =
  let uri =
    make_uri
      "getSynset"
      [ ("id", id); ("targetLang", "EN"); ("key", api_key ()) ]
  in
  try Some (fetch_json uri |> parse_babelnet_synset) with _ -> None

let cache = Hashtbl.create 32
let synset_cache = Hashtbl.create 64

let candidate_synsets target =
  let target_lower = String.lowercase_ascii target in
  match Hashtbl.find_opt cache target_lower with
  | Some syns -> syns
  | None ->
      let ids = get_synset_ids target_lower |> List.filter (fun id -> id <> "") in
      let syns = List.filter_map fetch_synset ids in
      Hashtbl.add cache target_lower syns;
      syns

let synset_by_id id =
  match Hashtbl.find_opt synset_cache id with
  | Some syn -> Some syn
  | None -> (
      match fetch_synset id with
      | Some syn -> Hashtbl.add synset_cache id syn; Some syn
      | None -> None)
