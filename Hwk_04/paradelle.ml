module type ParadelleS = sig
  type error = FileNotFound of string
             | IncorrectNumLines of int 
             | IncorrectLines of (int * int) list
             | IncorrectLastStanza

  type 'a result = Error of error
                 | Result of 'a

  val is_paradelle : string -> unit result
end

module ParadelleF (S : Sets.SetS) : ParadelleS = struct
  type error = FileNotFound of string
             | IncorrectNumLines of int 
             | IncorrectLines of (int * int) list
             | IncorrectLastStanza

  type 'a result = Error of error
                 | Result of 'a

  let length (list : 'a list) : int =
    List.fold_left (fun acc _ -> acc + 1) 0 list

  let rec rev (list : 'a list) : 'a list =
    List.fold_left (fun acc x -> x :: acc) [] list

  let is_elem_by (f : 'a -> 'b -> bool) (x : 'b) (lst : 'a list) : bool =
    List.fold_left (fun acc y -> acc || f y x) false lst

  let is_elem (x : 'a) (list : 'a list) : bool =
    is_elem_by (=) x list
  
  let dedup (lst : 'a list) : 'a list =
    List.fold_right (fun x acc ->
      if is_elem x acc then acc else x :: acc
    ) lst []

  let split_by (f : 'a -> 'b -> bool) (values : 'b list) (sep : 'a list) : 'b list list =
    let (result, current) =
      List.fold_left
        (fun (acc, curr) x ->
          if is_elem_by f x sep then
            (curr :: acc, [])
          else
            (acc, curr @ [x])
        )
        ([], [])
        values
    in
    rev (current :: result)

  let string_of_chars (chars : char list) : string =
    String.of_seq (List.to_seq chars)

  let chars_of_string (str : string) : char list =
    List.of_seq (String.to_seq str)

  let lift_r f a = Result (f a)

  let (|>>) (a: 'a result) (f: 'a -> 'b result) : 'b result =
    match a with
    | Error e -> Error e
    | Result v -> f v

  let read_file (filename: string) : string result =
    try
      Result (In_channel.with_open_text
                filename
                In_channel.input_all)
    with Sys_error msg ->
      Error (FileNotFound filename)

  let read_file_result (filename : string) : string list result =
    read_file filename |>> fun content ->
    Result (split_by (=) (chars_of_string content) ['\n']
            |> List.map string_of_chars)

  let normalize (line : string) : string =
    let chars = chars_of_string line in
    let cleaned =
      List.filter
        (fun c -> not (is_elem c ['.'; '!'; '?'; ','; ';'; ':'; '-';]))
        chars
    in
    String.lowercase_ascii (string_of_chars cleaned)
    |> String.trim

  let split_words (line : string) : string list =
    let chars = chars_of_string line in
    split_by (=) chars [' '; '\t']
    |> List.map string_of_chars
    |> List.filter (fun s -> s <> "")

  let group_stanzas (lines : string list) : string list list =
    split_by (=) lines [""]

  let stanza_to_words (stanza : string list) : string list =
    List.concat (List.map split_words stanza)

  let validate_line_count (stanzas : string list list)
                          : string list list result =
    let all_lines = List.concat stanzas in
    if length all_lines = 24 then Result stanzas
    else Error (IncorrectNumLines (length all_lines))

  let check_repetition (stanzas : string list list) : (int * int) list result =
    let equal_lists a b =
      let sa = List.sort String.compare a in
      let sb = List.sort String.compare b in
      sa = sb
    in

    let check_stanza si stanza =
      let base = si * 6 + 1 in
      let line_count = length stanza in
      
      if line_count <> 6 then
        List.init line_count (fun i -> (base + i, base + i))
      else
        match stanza with
        | [line1; line2; line3; line4; line5; line6] ->
            let words1 = split_words line1 in
            let words2 = split_words line2 in
            let words3 = split_words line3 in
            let words4 = split_words line4 in
            let words5 = split_words line5 in
            let words6 = split_words line6 in
            
            let errors = [] in
            let errors = if words1 <> words2 then (base, base + 1) :: errors else errors in
            let errors = if words3 <> words4 then (base + 2, base + 3) :: errors else errors in
            
            let words_1_4 = words1 @ words2 @ words3 @ words4 in
            let words_5_6 = words5 @ words6 in
            let errors = if not (equal_lists words_1_4 words_5_6) 
                        then (base + 4, base + 5) :: errors else errors in
            
            errors
        | _ -> List.init line_count (fun i -> (base + i, base + i))
    in

    let all_errors = List.mapi check_stanza stanzas |> List.concat in
    if all_errors = [] then Result []
    else Error (IncorrectLines all_errors)

  let combine_stanzas (stanzas : string list list) : string list =
    match stanzas with
    | a :: b :: c :: _ ->
        [a; b; c]
        |> List.map stanza_to_words
        |> List.concat
        |> dedup
    | _ -> []   

  let check_final_stanza (stanzas : string list list)
                         : unit result =
    match List.nth_opt stanzas 3 with
    | None -> Error IncorrectLastStanza
    | Some final ->
        let final_words = stanza_to_words final in
        let combined_words = combine_stanzas stanzas in
        
        (* Using sets to check last stanza requirement here. *)
        let s1_3 = List.fold_left (fun set word -> S.insert word set) S.empty combined_words in
        let s4 = List.fold_left (fun set word -> S.insert word set) S.empty final_words in
        
        let all_from_1_3_in_4 = List.for_all (fun word -> S.elem word s4) combined_words in
        let all_from_4_in_1_3 = List.for_all (fun word -> S.elem word s1_3) final_words in
        
        if all_from_1_3_in_4 && all_from_4_in_1_3 then Result ()
        else Error IncorrectLastStanza

  let is_paradelle (filename : string) : unit result =
    read_file_result filename
    |>> (lift_r (List.map normalize))
    |>> (lift_r group_stanzas)
    |>> validate_line_count
    |>> (fun stanzas ->
          check_repetition stanzas
          |>> (fun _ -> check_final_stanza stanzas))
end