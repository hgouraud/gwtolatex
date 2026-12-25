(* latex utilities *)
(* v1  Henri, 2023/10/16 *)

let simple_tag_1 t str =
  (* commands that take an argument: \cmd{...} scopes correctly *)
  let arg_cmds =
    [
      ("i", "textit");
      ("u", "underline");
      ("b", "textbf");
      ("em", "textit");
      ("strong", "textbf");
      ("tt", "texttt");
    ]
  in
  (* <small>/<big> must scale RELATIVE to the surrounding size: a
     <small>1558</small> marriage year inside a FontSize-tiny tree cell
     must come out smaller than tiny, not absolute \small (which is
     LARGER than tiny). \textsmaller/\textlarger come from the relsize
     package: add \usepackage{relsize} to Gw2LaTeX-env.tex. *)
  let rel_cmds = [ ("big", "textlarger"); ("small", "textsmaller") ] in
  let arg_cmds = arg_cmds @ rel_cmds in
  (* font-size SWITCHES: must be emitted as {\cmd ...} so the switch
     cannot escape its braces. *)
  let switches = [ ("tiny", "tiny") ] in
  (* \cmd{...} does not accept a paragraph break in its argument (<b>a<br>b</b>):
     use the equivalent switch. \underline has none, breaks become spaces. *)
  let par_switches =
    [
      ("i", "itshape");
      ("b", "bfseries");
      ("em", "itshape");
      ("strong", "bfseries");
      ("tt", "ttfamily");
      ("big", "larger");
      ("small", "smaller");
    ]
  in
  let par = Str.regexp "\n[ \t]*\n[ \t\n]*" in
  let has_par =
    try
      ignore (Str.search_forward par str 0);
      true
    with Not_found -> false
  in
  if str = "" then ""
  else if has_par && List.mem_assoc t par_switches then
    Format.sprintf "{\\%s %s}" (List.assoc t par_switches) str
  else if has_par && t = "u" then
    Format.sprintf "\\underline{%s}" (Str.global_replace par " " str)
  else
    match List.assoc_opt t arg_cmds with
    | Some cmd -> Format.sprintf "\\%s{%s}" cmd str
    | None -> (
        match List.assoc_opt t switches with
        | Some cmd -> Format.sprintf "{\\%s %s}" cmd str
        | None ->
            Printf.eprintf "funny tag 1 %s\n" t;
            Format.sprintf "\\underline{%s}" str)

let escape_aux str =
  let special =
    [
      ('&', "\\&{}");
      ('%', "\\%{}");
      ('#', "\\#{}");
      ('~', "\\~{}");
      ('^', "\\^{}");
      ('_', "\\_{}");
      (* dont escape $, {, } and \, we need them in the content *)
    ]
  in
  let b = Buffer.create 100 in
  String.iter
    (fun c ->
      try
        let s = List.assoc c special in
        Buffer.add_string b s
      with Not_found -> Buffer.add_char b c)
    str;
  Buffer.contents b

(*\includegraphics[width=1.50cm]{./images/chausey/andre.0.fauchon_villeplee.jpg}*)
(*\input{./images/chausey/some_file}*)
(* Do not escape the argument of these commands: it is a raw file name or
   path, not GeneWeb text - see also mkTex.ml's handling of \includegraphics
   arguments in image filenames. Add more command names here as needed. *)
let protected_commands = [ "\\includegraphics"; "\\input" ]

let escape str =
  let find_first str1 =
    List.fold_left
      (fun acc cmd ->
        match Sutil.contains_index str1 cmd with
        | -1 -> acc
        | i -> ( match acc with Some j when j <= i -> acc | _ -> Some i))
      None protected_commands
  in
  let rec loop str1 acc =
    match find_first str1 with
    | None -> acc ^ escape_aux str1
    | Some i -> (
        let j = try String.index_from str1 i '}' with Not_found -> -1 in
        match j with
        | -1 -> acc ^ str1
        | _ ->
            loop
              (String.sub str1 (j + 1) (String.length str1 - j - 1))
              (acc
              ^ escape_aux (String.sub str1 0 i)
              ^ String.sub str1 i (j - i + 1)))
  in
  loop str ""

(* Escape a plain text typed by the user in who_is_where.txt (description,
   credit). A character already escaped by hand (\&) is left as it is. *)
let escape_text str =
  let b = Buffer.create (String.length str + 8) in
  String.iteri
    (fun i c ->
      let escaped = i > 0 && str.[i - 1] = '\\' in
      match c with
      | ('&' | '%' | '#' | '_') when not escaped ->
          Buffer.add_char b '\\';
          Buffer.add_char b c
      | '^' when not escaped -> Buffer.add_string b "\\^{}"
      | c -> Buffer.add_char b c)
    str;
  Buffer.contents b

let guillemets_latex content =
  Str.global_replace (Str.regexp {|« |}) "«\\," content
  |> Str.global_replace (Str.regexp {| »|}) "\\,»"

(** Print [str] exactly as it is, like \verb, but with possible line breaks: a
    GeneWeb url has no space. The characters made active by babel (; : ! ?) are
    given by their code. *)
let literal str =
  let b = Buffer.create (2 * String.length str) in
  String.iter
    (function
      | ('{' | '}' | '$' | '%' | '#' | '_') as c ->
          Buffer.add_char b '\\';
          Buffer.add_char b c
      | '&' -> Buffer.add_string b "\\&\\allowbreak{}"
      | (';' | '?') as c ->
          Buffer.add_string b
            (Format.sprintf "\\char%d{}\\allowbreak{}" (Char.code c))
      | (':' | '!' | '\\' | '~' | '^' | '"' | '\'' | '`') as c ->
          Buffer.add_string b (Format.sprintf "\\char%d{}" (Char.code c))
      | c -> Buffer.add_char b c)
    str;
  Format.sprintf "{\\small\\ttfamily\\raggedright %s\\par}" (Buffer.contents b)
