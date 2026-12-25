(* Reading of the .ind file produced by makeindex *)

type item = {
  surname : string;
  first_name : string;
  photo_id : string;
  numbers : string list;
}

let empty_item = { surname = ""; first_name = ""; photo_id = ""; numbers = [] }
let is_arabic s = s <> "" && String.for_all (fun c -> c >= '0' && c <= '9') s

let is_roman s =
  s <> "" && String.for_all (fun c -> String.contains "ivxlcdm" c) s

(** A page reference as written by makeindex: "12", "iv", "12--14", "iv--vi" *)
let is_page s =
  let is_nbr s = is_arabic s || is_roman s in
  match Sutil.contains_index s "--" with
  | -1 -> is_nbr s
  | i ->
      is_nbr (String.sub s 0 i)
      && is_nbr (String.sub s (i + 2) (String.length s - i - 2))

let several_pages = function
  | [] -> false
  | [ p ] -> Sutil.contains p "--"
  | _ -> true

(* [split_pages parts] separates the text of an entry from the page
   references which end it. Only the trailing references are pages. *)
let split_pages parts =
  let rec loop pages = function
    | p :: rest when is_page p -> loop (p :: pages) rest
    | rest -> (List.rev rest, pages)
  in
  loop [] (List.rev parts)

(* \item Surname, First name (1), photo 3.5.1, 19, 24--26 *)

(** Parse a complete entry, continuation lines included *)
let parse_line line =
  let parts =
    String.split_on_char ',' line
    |> List.map String.trim
    |> List.filter (fun p -> p <> "")
  in
  let prefix = "photo " in
  let is_photo p = Sutil.start_with prefix 0 p in
  match split_pages parts with
  | [], _ | _, [] -> empty_item
  | surname :: rest, numbers ->
      let photo_id =
        match List.find_opt is_photo rest with
        | Some p ->
            let l = String.length prefix in
            String.sub p l (String.length p - l)
        | None -> ""
      in
      let first_name =
        List.filter (fun p -> not (is_photo p)) rest |> String.concat ", "
      in
      { surname; first_name; photo_id; numbers }

(** makeindex folds long entries: a line starting with a tab continues the
    previous one. It must be joined before parsing, as the fold may come right
    after the name. *)
let read_items ic =
  let rec loop acc current =
    match input_line ic with
    | exception End_of_file -> List.rev (current :: acc)
    | line when line <> "" && line.[0] = '\t' ->
        loop acc (current ^ " " ^ String.trim line)
    | line -> loop (current :: acc) (String.trim line)
  in
  loop [] "" |> List.map parse_line
