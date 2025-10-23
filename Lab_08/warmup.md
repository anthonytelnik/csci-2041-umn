# Step 1: Read the file and split it
(Function) read_file: string -> string list

Reads text file and returns list of lines

# Step 2: Normalize the lines
(Function) normalize: string -> string

Converts characters to lowercase, removes punctuation and reduces spaces and tabs

# Step 3: Split lines into words
(Function) split_words: string -> string list

Splits line into individual words

# Step 4: Group into stanzas
(Function) group_stanzas: string list -> string list list


Groups the poem lines into stanzas separated by blank lines

# Step 5: Turn stanza lists to word lists
(Function) stanza_to_words: string list -> string list

Converts each line of a stanza into a list of words