open! Core

let english_adjectives_as_string =
  [%embed_file_as_string "lib/english-adjectives.txt"]

let english_adjectives_arr =
  Array.of_list
    (StringLabels.split_on_char ~sep:'\n' english_adjectives_as_string)

let english_nouns_as_string = [%embed_file_as_string "lib/english-nouns.txt"]

let english_nouns_arr =
  Array.of_list (StringLabels.split_on_char ~sep:'\n' english_nouns_as_string)

let () = Random.self_init ()

let generate_server_id () =
  let rnd_noun_idx = Random.int (Array.length english_nouns_arr) in
  let rnd_noun = english_nouns_arr.(rnd_noun_idx) in
  let rnd_adjective_idx = Random.int (Array.length english_adjectives_arr) in
  let rnd_adjective = english_adjectives_arr.(rnd_adjective_idx) in
  Printf.sprintf "%s-%s" rnd_adjective rnd_noun
