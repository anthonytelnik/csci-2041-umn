# Step 1: Read the file and split it
(Function) read_file_result: string -> string list result

Reads text file and returns list of lines

# Step 2: Normalize the lines
(Function) normalize: string -> string

Converts characters to lowercase, removes punctuation and reduces spaces and tabs

# Step 3: Group into stanzas
(Function) group_stanzas: string list -> string list list

Groups the poem lines into stanzas separated by blank lines

# Step 4: Validate line count and remove empty lines
(Function) validate_line_count : string list list -> string list list result

Checks if the stanzas have 24 lines in total

# Step 5: Check line repetition
(Function) check_repetition : string list list -> (int * int) list result

Checks that lines 1 and 2 are the same and lines 3 and 4 are also the same
Checks that Line 5 and 6 use only the words from lines 1–4

# Step 6: Combine words from first three stanzas
(Function) combine_stanzas : string list list -> string list

Combines the first three stanzas into a single word list

# Step 7: Check final stanza
(Function) check_final_stanza : string list list -> string list -> unit result

Checks that the final stanza uses only words from the first three stanzas, and uses all of them at least once

# Step 8: Checks if it is a paradelle

(Function) is_paradelle : string -> unit result

Uses all function in the pipeline to check if it is a paradelle

let is_paradelle (filename : string) : unit result =
  read_file_result filename
  |>> (lift_r (List.map normalize))
  |>> (lift_r group_stanzas)
  |>> validate_line_count
  |>> (fun stanzas ->
        check_repetition stanzas
        |>> (fun _ ->
              check_final_stanza stanzas (combine_stanzas stanzas)))