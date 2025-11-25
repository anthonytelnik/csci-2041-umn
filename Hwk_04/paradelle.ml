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


  (* Our "lifting" function and the pipeline operator
    for 'a result types used in pipeline_conditions_3
    in the pipeline_A/B.ml files.
  *)
  let lift_r f a = Result (f a)

  let (|>>) (a: 'a result) (f: 'a -> 'b result) : 'b result =
    match a with
    | Error e -> Error e
    | Result v -> f v

  (* A function to read a file and produce a string result.
    This could be used as an early step in your pipeline.
  *)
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
    let replaced =
      List.map
        (fun c ->
          if is_elem c ['.'; '!'; '?'; ','; ';'; ':'; '-'] then ' '
          else c
        )
        chars
    in
    String.lowercase_ascii (string_of_chars replaced)
    |> String.trim

  let split_words (line : string) : string list =
    let chars = chars_of_string line in
    split_by (=) chars [' '; '\t']
    |> List.map string_of_chars
    |> List.filter (fun s -> s <> "")

  let group_stanzas (lines : string list) : string list list =
    split_by (=) lines [""]
    |> List.filter (fun s -> s <> [])

  let stanza_to_words (stanza : string list) : string list =
    List.concat (List.map split_words stanza)

  let validate_line_count (stanzas : string list list)
                          : string list list result =
    let all_lines = List.concat stanzas in
    if length all_lines = 24 then Result stanzas
    else Error (IncorrectNumLines (length all_lines))


  let check_stanza (si : int) (stanza : string list) : (int * int) list =
    let base = si * 6 + 1 in
    match stanza with
    | [l1; l2; l3; l4; l5; l6] ->
        let w1 = split_words l1 in
        let w2 = split_words l2 in
        let w3 = split_words l3 in
        let w4 = split_words l4 in
        let w5 = split_words l5 in
        let w6 = split_words l6 in

        let errors = [] in
        let errors = if w1 <> w2 then (base, base+1) :: errors else errors in
        let errors = if w3 <> w4 then (base+2, base+3) :: errors else errors in
        let bank_a = w1 @ w3 |> List.sort compare in
        let bank_b = w2 @ w4 |> List.sort compare in
        let words_5_6 = w5 @ w6 |> List.sort compare in
        
        let valid = (words_5_6 = bank_a) || (words_5_6 = bank_b) in

        let errors =
          if not valid then (base+4, base+5) :: errors else errors
        in

        errors

    | _ ->
        List.init (length stanza) (fun i -> (base+i, base+i))


  let check_repetition (stanzas : string list list) : (int * int) list result =
    match stanzas with
    | s1 :: s2 :: s3 :: _ ->
        let errs =
          List.concat [
            check_stanza 0 s1;
            check_stanza 1 s2;
            check_stanza 2 s3;
          ]
        in
        if errs = [] then Result []
        else Error (IncorrectLines errs)

    | _ ->
        Error (IncorrectNumLines (length (List.concat stanzas)))

  let combine_stanzas (stanzas : string list list) : string list =
    match stanzas with
    | a :: b :: c :: _ ->
        [a; b; c]
        |> List.map stanza_to_words
        |> List.concat
        |> dedup
    | _ -> []   

  (* Using sets to check last stanza requirement here. *)
  let check_final_stanza (stanzas : string list list) : unit result =
      match List.nth_opt stanzas 3 with
      | None -> Error IncorrectLastStanza
      | Some final ->
          let first_three_stanzas = 
            match stanzas with
            | s1 :: s2 :: s3 :: _ -> [s1; s2; s3]
            | _ -> [] 
          in
          let l1_3 = List.concat (List.map stanza_to_words first_three_stanzas) in
          let l4 = stanza_to_words final in
          let s1_3 = List.fold_left (fun set w -> S.insert w set) S.empty l1_3 in
          let s4 = List.fold_left (fun set w -> S.insert w set) S.empty l4 in
          let all_1_3_in_4 = List.for_all (fun w -> S.elem w s4) l1_3 in
          let all_4_in_1_3 = List.for_all (fun w -> S.elem w s1_3) l4 in
          if all_1_3_in_4 && all_4_in_1_3 then Result ()
          else Error IncorrectLastStanza


  let is_paradelle (filename : string) : unit result =
      read_file_result filename
      |>> (lift_r (List.map normalize))
      |>> (lift_r group_stanzas)
      |>> validate_line_count
      |>> (fun stanzas ->
            check_repetition stanzas
            |>> (fun _ ->
                  check_final_stanza stanzas))
end