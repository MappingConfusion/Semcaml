type pos = Noun | Verb | Adj | Adv

type synset_id = string

type synset = {
  id: synset_id;
  lemmas: string list;
  pos: pos;
  gloss: string option;
}

type word = string
type context = string list

type disambiguation_request = {
  target: word;
  context: context;
  candidates: synset list;
}
