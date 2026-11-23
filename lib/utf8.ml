(* Byte-level UTF-8 validation. Refusals report the offset of the first invalid
   sequence. Licence: AGPL-3.0-or-later; see README.md. *)

let is_continuation byte = byte land 0xC0 = 0x80

let first_invalid (input : string) : int option =
  let length = String.length input in
  let code index = Char.code input.[index] in
  (* [follows start count low high] checks the bytes after the lead byte of a
     multi-byte sequence. [count] is the number of continuation bytes. *)
  let follows start count low high =
    if start + count >= length then Some start
    else if code (start + 1) < low || code (start + 1) > high then Some start
    else
      let rec check index =
        if index > count then None
        else if is_continuation (code (start + index)) then check (index + 1)
        else Some start
      in
      check 2
  in
  let rec scan index =
    if index >= length then None
    else
      let byte = code index in
      if byte < 0x80 then scan (index + 1)
      else if byte < 0xC2 then Some index
      else if byte <= 0xDF then
        match follows index 1 0x80 0xBF with
        | None -> scan (index + 2)
        | error -> error
      else if byte = 0xE0 then
        match follows index 2 0xA0 0xBF with
        | None -> scan (index + 3)
        | error -> error
      else if byte >= 0xE1 && byte <= 0xEC then
        match follows index 2 0x80 0xBF with
        | None -> scan (index + 3)
        | error -> error
      else if byte = 0xED then
        match follows index 2 0x80 0x9F with
        | None -> scan (index + 3)
        | error -> error
      else if byte <= 0xEF then
        match follows index 2 0x80 0xBF with
        | None -> scan (index + 3)
        | error -> error
      else if byte = 0xF0 then
        match follows index 3 0x90 0xBF with
        | None -> scan (index + 4)
        | error -> error
      else if byte >= 0xF1 && byte <= 0xF3 then
        match follows index 3 0x80 0xBF with
        | None -> scan (index + 4)
        | error -> error
      else if byte = 0xF4 then
        match follows index 3 0x80 0x8F with
        | None -> scan (index + 4)
        | error -> error
      else Some index
  in
  scan 0
