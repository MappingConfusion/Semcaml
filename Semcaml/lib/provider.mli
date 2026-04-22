open Synset

val provider_name : unit -> string
val candidate_synsets : string -> synset list
val synset_by_id : synset_id -> synset option
