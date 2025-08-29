(* split string into words *)
let split_string s =
  let rec aux acc current = function
    | [] -> if current = "" then List.rev acc else List.rev (current :: acc)
    | ' ' :: rest ->
             if current = "" then aux acc "" rest
             else aux (current :: acc) "" rest
    | c :: rest -> aux acc (current ^ String.make 1 c) rest
  in 
  aux [] "" (String.to_seq s |> List.of_seq)
;;

(* count frequency *)
let count_words words =
  let rec update_count word = function
    | [] -> [(word, 1)]
    | (w, count) :: rest when w = word -> (w, count + 1) :: rest 
    | pair :: rest -> pair :: update_count word rest
  in
  List.fold_left (fun acc word -> update_count word acc) [] words
;;

(* find most common word *)

let most_common_word word_counts =
  let rec find_max max_count max_word = function
    | [] -> max_word
    | (word, count) :: rest ->
      if count > max_count then find_max count word rest
      else find_max max_count max_word rest
  in
  match word_counts with
        | [] -> None
        | (first_word, first_count)  :: rest ->
          Some (find_max first_count first_word rest)
;;

let text_stats text =
  let words = split_string (String.lowercase_ascii text) in
  let word_count = List.length words in
  let char_count = String.length text in
  let unique_words = List.length (count_words words) in
  let word_frequencies = count_words words in
  let most_common = most_common_word word_frequencies in

  Printf.printf "Text Statistics\n";
  Printf.printf "Characters: %d\n" char_count;
  Printf.printf "Words: %d\n" word_count;
  Printf.printf "unique words: %d\n" unique_words;
  (match most_common with
   | Some word -> Printf.printf "Most common word: %s\n" word
   | None -> Printf.printf "No words found!"
  );

  Printf.printf "\nWord frequencies: \n";
  List.iter (fun (word, count) -> 
    Printf.printf "%s: %d\n" word count) word_frequencies


let () = text_stats "The quick brown fox jumps over the lazy fox. The dog was very lazy"
