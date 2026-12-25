(* Copyright (c) 2013 H.Gouraud *)
open Gwtolatex
open Config
module Driver = Geneweb_db.Driver

type _name = string * string

let ( // ) = Filename.concat

(* TODO suppress (pages liées) and (modifier) in m=NOTES *)
(* TODO suppress "base chausey ..." *)

let new_tree = ref [ [] ]
let new_row = ref []
let c_width = ref 0
let c_span = ref 1
let c_typ = ref ""
let c_txt = ref ""
let c_item = ref ""
let c_img = ref ""

(* execution context *)
let gw_dir = ref (try Sys.getenv "GW_BIN" with Not_found -> "./")
let _passwd = ref ""
let out_file = ref ""
let dev = ref false
let dry_run = ref false
let gwtest = ref false
let second = ref false
let index = ref 0
let dict1 = ref (Hashtbl.create 100)
let dict2 = ref (Hashtbl.create 100)

(* image_id -> photo credit / source, from the 5th field of who_is_where.txt *)
let dict_credits = ref (Hashtbl.create 100)

(* Records for the <x PhotoCredits> table: one (aux_label, photo_number,
   credit) per printed photo that has a credit. The page is unknown here (only
   pdflatex knows it), so it is resolved later by the mkPhotoCredits post-pass
   from the .aux, which looks up each aux_label. *)
(* Body photos for PhotoCredits: (aux_label, image_id, number, file, credit). *)
let photocredits = ref []

(* Portraits for PhotoCredits, de-duplicated by image_id. A portrait is
   pictured many times (once per individual page, many times inside trees), so
   we keep ONE record per id and prefer the individual-page occurrence, which
   alone carries a page number (ch.sec.0) and a \label. Value:
   (number_opt, file, credit) - number_opt = Some "ch.sec.0" once an
   individual-page occurrence was seen, None while only tree occurrences were. *)
let portrait_recs : (int, string option * string * string) Hashtbl.t =
  Hashtbl.create 100

(* True while rendering the cells of a tree (bigtree / dag): a portrait drawn
   there is a repeat, not the person's individual-page portrait, so it must not
   grab a page number nor emit a \label. *)
let in_tree = ref false

(* <x ShowNoCredits on> : also list the credit-less photos. In per-page mode it
   controls whether they appear in the page block; in global mode it feeds the
   mkPhotoCredits post-pass via the .pcredits header. *)
let show_no_credits = ref false

(* <x PhotoCredits on> : per-page mode. Instead of a global chapter, a small
   "Crédits" block is emitted at the end of each personal page. page_images
   accumulates that page's photos/portraits as (kind, number, credit); it is
   emitted and cleared at the page boundary. Needs no page numbers, no .aux and
   no post-pass. *)
let per_page_credits = ref false
let page_images = ref []
let img_name_list = ref []
let img_ok_list = ref []

(* Canonical lookup of an image id by (possibly TeX-escaped) file name.
   Uses MkImgDict.canonical_img_name so lookup and dictionary construction
   share the same normalisation.  Returns None for unknown names; callers
   use 0 as the "unknown" sentinel, which MkImgDict guarantees is never a
   real image id. *)
let lookup_image_id name =
  let n = MkImgDict.canonical_img_name (Sutil.replace_str "\\_{}" "_" name) in
  List.assoc_opt n !img_name_list

let missing_tags = ref []

(* Assumes we are running in bases folder GeneWeb security constraint *)
let gw2l_dist = ref "./gw2l_dist"
let livres = ref "../livres"
let test = ref false
let follow = ref false
let test_nb = ref 0

(* current values *)
let _treemode = ref 0
let passe = ref 0
let caption = ref ""

(* launch setup *)
let bases = ref ""
let basename = ref "x"
let passwd = ref ""
let family = ref ""
let debug = ref 0
let verbose = ref false
let treemode = ref 1

(* chapter section images numbering *)
let chapter = ref 0
let section = ref 0
let subsection = ref 0
let subsubsection = ref 0
let current_level = ref 0
let image_nbr = ref 0
let images_in_page = ref []

(* Part 1 - bootstrap of who_is_where.txt. When that file is absent, we still
   run, and collect here every document photo filename actually referenced
   (body images, i.e. not portraits nor vignettes). At the end a skeleton
   who_is_where.txt listing them is written for the user to complete. *)
let who_existed = ref true
let used_images = ref []

(* Portraits used by the document, collected in tag_img. Each is
   (filename, first_name, surname, occ_string): the person is known, so the
   skeleton entry can carry its \index line ready-made. *)
let used_portraits = ref []

(* Number of text columns currently open via <x Columns N> (1 = none). A
   \begin{multicols} is closed by the next <x Columns 1>, or automatically at
   the next section (a \section may not sit inside multicols), keeping the
   two-column body local to the content under one heading. *)
let multicols_n = ref 1

(* defaults *)
let imgwidth_default = 5.1
let portraitwidth_default = 5.1
let textwidth_default = 15.5
let textheight_default = 24.5
let rulethickns_default = 0.5
let vignwidth_default = 1.5
let margin_default = 2.5
let colsep_default = 0.05

let make_conf xbases xbasename xpasswd xfamily xdebug xverbose xtreemode =
  let conf =
    {
      bases = xbases;
      basename = xbasename;
      passwd = xpasswd;
      family = xfamily;
      debug = xdebug;
      verbose = xverbose;
      treemode = xtreemode;
      (* formatting *)
      unit = "cm";
      textwidth = textwidth_default;
      textheight = textheight_default;
      margin = margin_default;
      colsep = colsep_default;
      rulethickns = rulethickns_default;
      fontsize = "";
      imgwidth = imgwidth_default;
      vignwidth = vignwidth_default;
      portraitwidth = imgwidth_default;
      sideways = false;
      twopages = false;
      samepage = false;
      double = false;
      expand = 0;
      split = 0;
      (* mkTex *)
      arbres = true;
      collectimages = true;
      sectiononatag = true;
      highlights = [];
      hrule = true;
      imagelabels = 3;
      nbimgperline = 3;
      offset = false;
      wide = false;
      hoffset = 0.0;
      voffset = 0.0;
    }
  in
  conf

type _p_type = Str | Int | Bool

let string_conf conf =
  let config_str =
    [
      Format.sprintf "Configuration\n";
      Format.sprintf "  Launch parameters:\n";
      Format.sprintf "    bases = %s\n" conf.bases;
      Format.sprintf "    basename = %s\n" conf.basename;
      Format.sprintf "    passwd = %s\n"
        (if conf.passwd = "" then "" else Sutil.hidden);
      Format.sprintf "    family = %s\n" conf.family;
      Format.sprintf "    debug = %d\n" conf.debug;
      Format.sprintf "    verbose = %s\n"
        (if conf.verbose then "true" else "false");
      Format.sprintf "    treemode = %d\n" conf.treemode;
      Format.sprintf "  Formatting:\n";
      Format.sprintf "    unit = %s\n" conf.unit;
      Format.sprintf "    textwidth = %1.2f\n" conf.textwidth;
      Format.sprintf "    textheight = %1.2f\n" conf.textheight;
      Format.sprintf "    margin = %1.2f\n" conf.margin;
      Format.sprintf "    colsep = %1.2f\n" conf.colsep;
      Format.sprintf "    rulethickns = %1.2f (pt)\n" conf.rulethickns;
      Format.sprintf "    fontsize = %s\n" conf.fontsize;
      Format.sprintf "    imgwidth = %1.2f\n" conf.imgwidth;
      Format.sprintf "    vignwidth = %1.2f\n" conf.vignwidth;
      Format.sprintf "    portraitwidth = %1.2f\n" conf.portraitwidth;
      Format.sprintf "  Other params :\n";
      Format.sprintf "    collectimages = %s\n"
        (if conf.collectimages then "true" else "false");
      Format.sprintf "    sectiononatag = %s\n"
        (if conf.sectiononatag then "true" else "false");
      Format.sprintf "    nbimgperline = %d\n" conf.nbimgperline;
      Format.sprintf "    sideways = %s\n"
        (if conf.sideways then "true" else "false");
      Format.sprintf "    twopages = %s\n"
        (if conf.twopages then "true" else "false");
      Format.sprintf "    samepage = %s\n"
        (if conf.samepage then "true" else "false");
      Format.sprintf "    double = %s\n"
        (if conf.double then "true" else "false");
      Format.sprintf "    arbres =  %s\n"
        (if conf.arbres then "true" else "false");
      Format.sprintf "    split =  %d\n" conf.split;
    ]
  in
  String.concat "" config_str

let dump_conf conf =
  let config_str = string_conf conf in
  Printf.eprintf "%s" config_str

let print_conf conf =
  let config_str = string_conf conf in
  Format.sprintf "\\begin{verbatim}\n%s\\end{verbatim}" config_str

let strip_tr_sp s =
  let b = Buffer.create (String.length s) in
  let len =
    let rec loop i =
      if i < 0 then 0
      else
        match s.[i] with ' ' | '\t' | '\r' | '\n' -> loop (i - 1) | _ -> i + 1
    in
    loop (String.length s - 1)
  in
  let rec loop i =
    if i = len then Buffer.contents b
    else
      match s.[i] with
      | '\r' -> loop (i + 1)
      | ' ' | '\t' ->
          let rec loop0 j =
            if j = len then Buffer.contents b
            else
              match s.[j] with
              | ' ' | '\t' | '\r' -> loop0 (j + 1)
              | '\n' -> loop j
              | _ ->
                  Buffer.add_char b s.[i];
                  loop (i + 1)
          in
          loop0 (i + 1)
      | c ->
          Buffer.add_char b c;
          loop (i + 1)
  in
  loop 0

let chop_body n body = String.sub body 0 (min n (String.length body))

(* returns content between matching tags, and following body *)
let _find_matching_tag name body =
  let rec match_tag i body =
    if i >= String.length body - 1 then ("", "")
    else
      let j =
        try String.index_from body i '<'
        with Not_found | Invalid_argument _ -> -1
      in
      if j = -1 then (
        Printf.eprintf "Cannot find matching tag: %s, %s\n" name
          (chop_body 50 body);
        ("", ""))
      else if String.length body > j + 1 && body.[j + 1] = '/' then
        let found =
          let rec loop k =
            if k = String.length name then true
            else if body.[j + 2 + k] = name.[k] then loop (k + 1)
            else false
          in
          loop 0
        in
        if found then
          (* <tag>content</tag>, body *)
          let content = String.sub body 0 j in
          let body =
            String.sub body
              (j + 3 + String.length name)
              (String.length body - (j + 3 + String.length name))
          in
          let body =
            if body <> "" && body.[0] = '\n' then
              String.sub body 1 (String.length body - 1)
            else body
          in
          (content, body)
        else match_tag (j + 1) body
      else match_tag (j + 1) body
  in
  match_tag 0 body

(* scan <a href="...">xxx</a> * to extract xxx *)
let get_a_content line =
  let i = try String.index_from line 0 '>' with Not_found -> -1 in
  let j = try String.index_from line i '<' with Not_found -> -1 in
  if i <> -1 && j <> -1 then String.sub line (i + 1) (j - i - 1) else ""

let rec dump children l =
  let tab l =
    let rec loop acc i = if i = l then acc else loop (acc ^ "..") (i + 1) in
    loop ".." 0
  in
  Printf.eprintf "%sChildren: %d\n" (tab l) (List.length children);
  List.iter
    (fun elt ->
      match elt with
      | Text t -> Printf.eprintf "%sTxt: (%s)\n" (tab l) t
      | Element (n, _a, c) ->
          Printf.eprintf "%sElt: %s\n" (tab l) n;
          dump c (l + 1))
    children;
  Printf.eprintf "%sEnd children:\n" (tab l)

let _dump_tag elt =
  match elt with
  | Element (name, attributes, children) ->
      Printf.eprintf "<begin %s>\n" name;
      List.iter
        (fun ((_a, b), c) -> Printf.eprintf "  attr: %s=%s\n" b c)
        attributes;
      dump children 0;
      Printf.eprintf "<end %s>\n" name
  | Text s -> Printf.eprintf "Text elt: (%s)\n" s

(* TODO find TaTeX equivalent string *)
(*
    & % $ # _ { } ~ ^ \

Outside \verb, the first seven of them can be typeset 
by prepending a backslash; for the other three,
use the macros \textasciitilde, \textasciicircum, and \textbackslash.
*)

(* Canonical highlight key, order-independent, so that however a person's name
   is presented. It drops parentheses and commas, lowercases ASCII, and
   collapses runs of whitespace to single spaces - but KEEPS the word order.
   So "(Marie, Albert (1))" and "Marie Albert 1" both become "marie albert 1".
   Word order matters here because the <x HighLight> command now stores every
   acceptable order explicitly (fn sn, sn fn, and their (oc) variants), so we
   must NOT sort - sorting would make unrelated swapped-name persons collide. *)
let norm_hl s =
  let b = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      match c with
      | '(' | ')' | ',' -> Buffer.add_char b ' '
      | 'A' .. 'Z' -> Buffer.add_char b (Char.chr (Char.code c + 32))
      | '\t' | '\n' -> Buffer.add_char b ' '
      | c -> Buffer.add_char b c)
    s;
  String.split_on_char ' ' (Buffer.contents b)
  |> List.filter (fun x -> x <> "")
  |> String.concat " "

let get_att_list attributes =
  List.fold_left (fun acc ((_, k), v) -> (k, v) :: acc) [] attributes

let print_image conf (im_type, name, (ch, sec, ssec, sssec), nb) =
  let _trace =
    Format.sprintf "Type: %s, name: %s, (%d, %d, %d, %d), nb: %d"
      (match im_type with
      | Portrait -> "Portrait"
      | Images -> "Images"
      | Imagek -> "Imagek"
      | Vignette -> "Vignette"
      | Wide -> "Wide")
      name ch sec ssec sssec nb
  in
  let wide = Sutil.contains name "-wide" in
  match im_type with
  | Portrait ->
      (* TODO manage images location *)
      Format.sprintf "\n\\includegraphics[width=%1.2f%s]{%s%s%s.%s}\n"
        conf.portraitwidth
        conf.unit (* 5 cm in page mode, 1.5 cm in table mode *)
        (String.concat Filename.dir_sep [ "."; "images"; conf.basename ])
        Filename.dir_sep
        (* GeneWeb replaces ' ' by '_' in key computations *)
        (Sutil.lower name |> Sutil.replace '-' '_' |> Sutil.replace ' ' '_')
        "jpg"
  | Imagek ->
      (* TODO manage images location *)
      Format.sprintf "\n\\includegraphics[width=%1.2f%s]{%s%s%s.%s}\n"
        conf.imgwidth conf.unit (* 5 cm in page mode, 1.5 cm in table mode *)
        (String.concat Filename.dir_sep [ "."; "images"; conf.basename ])
        Filename.dir_sep
        (* GeneWeb replaces ' ' by '_' in key computations *)
        (Sutil.lower name |> Sutil.replace '-' '_' |> Sutil.replace ' ' '_')
        "jpg"
  | Images | Wide ->
      let image_id =
        match lookup_image_id name with
        | Some id -> id
        | None ->
            (* normal case: who_is_where only lists photos with at least
               two identified persons; id 0 = no person index *)
            if !verbose then
              Printf.eprintf "Print image: (%s) sans index de personnes\n" name;
            0
      in
      let _anx_page, _desc, _fname, _key_l, _key_l_2, _image_occ =
        match Hashtbl.find_opt !dict1 image_id with
        | Some (anx_page, desc, fname, key_l, key_l_2, image_occ) ->
            (anx_page, desc, fname, key_l, key_l_2, image_occ)
        | None ->
            if image_id <> 0 then
              Printf.eprintf "Print image: %d non existant (2)!\n" image_id;
            (0, "dummy", "", [], [], [])
      in
      if image_id <> 0 then img_ok_list := image_id :: !img_ok_list;
      Format.sprintf "\n\\includegraphics[width=%1.2f%s]{%s%s%s}\n"
        (if wide then conf.textwidth else conf.imgwidth)
        conf.unit (* 5 cm in page mode, 1.5 cm in table mode *)
        (String.concat Filename.dir_sep [ "."; "src"; conf.basename; "images" ])
        Filename.dir_sep name
      (* TODO deal with !caption here, possibly \begin{image}...\end{image} *)
  | Vignette ->
      Format.sprintf "\\includegraphics[width=%1.2f%s]{%s%s%s}\n" conf.vignwidth
        conf.unit
        (String.concat Filename.dir_sep [ "."; "src"; conf.basename; "images" ])
        Filename.dir_sep name

(* ignore tag but read children *)
let dummy_tags_0 = [ "body"; "html"; "center"; "bdo"; "table" ]

(* ignore tag, skip to end *)
let dummy_tags_1 = [ "!--"; "samp" ]

let dummy_tags_2 =
  [
    "col";
    "!DOCTYPE";
    "!doc";
    "imgsrc";
    "fontcolor";
    "input";
    "link";
    "meta";
    "nav";
    "option";
    "wide";
  ]

let dummy_tags_3 =
  [ "button"; "head"; "form"; "select"; "colgroup"; "script"; "title"; "style" ]

(* process commands to build a full page page *)
(* used for tree displays and large images *)
(* various commands govern the layout *)
(* as well as captions, labels and fig numbers *)
(* obsolete *)

let skip_m_cmd = [ "MOD_NOTES" ]
let _one_page och line = output_string och line

(* true while walking inside a <span mode="tex"> subtree: content there is
   literal, hand-authored LaTeX (with { } already restored from the
   brace markers set up by protect_tex_braces) and must NOT be escaped.
   Everywhere else, text nodes are ordinary GeneWeb content (notes,
   sources, names...) and must be escaped before landing in the .tex file. *)
let in_tex_raw = ref false

(* Placeholder markers used by protect_tex_braces to shield literal { and }
   from the HTML parser (which discards them, and would eat a NUL-based
   marker too - see protect_tex_braces below for why). Defined here so the
   Text node case in process_tree_cumul can restore them. *)
let brace_open_marker = "\xEE\x80\x80" (* U+E000 *)
let brace_close_marker = "\xEE\x80\x81" (* U+E001 *)
let nbsp_marker = "\xEE\x80\x82" (* U+E002 *)

(** process_tree_cumul accumulates results in a string each tag is processed
    according to its role *)

let rec process_tree_cumul conf base och cumul tree (row, col) =
  let get_child children =
    List.fold_left
      (fun acc c -> acc ^ process_tree_cumul conf base och "" c (row, col))
      "" children
  in

  let continue cumul children =
    List.fold_left
      (fun acc c -> acc ^ process_tree_cumul conf base och cumul c (row, col))
      cumul children
  in

  let make_image_str name k content mode caption =
    let vignette = Sutil.contains name "-vignette" in
    (* Bootstrap collection (Part 1): a body photo is one with no portrait key
       and that is not a vignette. Record its filename (wide or normal) so an
       absent who_is_where.txt can be scaffolded from what the document uses. *)
    if k = "" && not vignette then used_images := name :: !used_images;
    if k = "" && (not vignette) && not (mode = "wide") then incr image_nbr;
    match mode with
    | "wide" ->
        (* TODO rework. Do not use figure. Has its own numbering scheme! *)
        let minipage_b = Format.sprintf "\\begin{figure}" in
        let minipage_e = Format.sprintf "\\end{figure}" in
        let caption =
          if caption <> "" then
            Format.sprintf "\\captionof{figure}{{\\it %s}}" caption
          else ""
        in
        Format.sprintf "%s%s\\includegraphics[width=%2.2f%s]{%s%s%s}%s%s"
          content minipage_b conf.textwidth
          conf.unit (* 5 cm in page mode, 1.5 cm in table mode *)
          (String.concat Filename.dir_sep
             [ "."; "src"; conf.basename; "images" ])
          Filename.dir_sep name caption minipage_e
    | _ ->
        let image =
          ( Images,
            name,
            (!chapter, !section, !subsection, !subsubsection),
            !image_nbr )
        in
        if conf.collectimages && k = "" && not vignette then (
          images_in_page := image :: !images_in_page;
          match conf.imagelabels with
          | 1 ->
              Format.sprintf "%s{\\raisebox{.6ex}{\\small (%d)}}" content
                !image_nbr
          | 2 ->
              Format.sprintf "%s{\\raisebox{.6ex}{\\small (%d.%d)}}" content
                !chapter !image_nbr
          | 3 ->
              Format.sprintf "%s{\\raisebox{.6ex}{\\small (%d.%d.%d)}}" content
                !chapter !section !image_nbr
          | 4 ->
              Format.sprintf "%s{\\raisebox{.6ex}{\\small (%d.%d.%d.%d)}}"
                content !chapter !section !subsection !image_nbr
          | _ ->
              Format.sprintf "%s{\\raisebox{.6ex}{\\small (%d.%d.%d)}}" content
                !chapter !section !image_nbr)
        else content
  in

  (* SRC file typically contain mapped images *)
  (* for more complex SRC files, see later!! *)
  (*
  <!-- mapped image -->
  <h1>La Grande Île</h1>
  <img SRC="%sm=IM;s=grande-ile-aerien.jpg" border="0" usemap="#Grande-Ile-Aerien">
  <map name="Grande-Ile-Aerien">
  *)
  let read_src_file v content =
    let src_dir =
      String.concat Filename.dir_sep [ "."; "src"; conf.basename ]
    in
    match open_in (Filename.concat src_dir (v ^ ".txt")) with
    | exception _ ->
        Format.sprintf " (Missing file %s) "
          (Lutil.escape (Filename.concat src_dir (v ^ ".txt")))
    | ic ->
        let file = really_input_string ic (in_channel_length ic) in
        if not (Sutil.contains file "usemap=") then
          Format.sprintf
            "{\\it %s}\\footnote{Fichier SRC ou DOC. tbd plus-tard}" content
        else
          (* TODO use lower!! *)
          let i0 = Sutil.contains_index file "<img src=" in
          let i1 = Sutil.contains_index file "<img SRC=" in
          let i = match (i0, i1) with -1, -1 -> -1 | _, _ -> max i0 i1 in
          let j = if i >= 0 then String.index_from file i '>' else -1 in
          if i = -1 || j = -1 || i + 9 >= String.length file || j - i - 9 < 0
          then
            Format.sprintf "Funny SRC content %s"
              (Lutil.escape (Filename.concat src_dir (v ^ ".txt")))
          else
            let href = String.sub file (i + 9) (j - i - 9) in
            let href_attrl = Hutil.split_href href in
            let k = Hutil.get_href_attr "k" href_attrl in
            let s = Hutil.get_href_attr "s" href_attrl in
            if s <> "" then
              (* TODO see if wide/caption can be used here *)
              make_image_str s k content "" ""
              ^ "\\footnote{Image (peut être) cliquable sur la version \
                 Internet}"
            else Format.sprintf "Funny SRC content %s" (Lutil.escape href)
  in

  (* NOTES file - legacy filesystem inliner, no longer wired into tag_a (a
     NOTES link now renders as its anchor text; see the m=NOTES branch below).
     Kept, underscore-prefixed, in case a future structural inliner needs it. *)
  let _read_notes_file f content =
    let notes_dir =
      String.concat Filename.dir_sep [ "."; conf.basename ^ ".gwb"; "notes_d" ]
    in
    match open_in (Filename.concat notes_dir (f ^ ".txt")) with
    | exception _ ->
        Format.sprintf " (Missing file %s) "
          (Lutil.escape (Filename.concat notes_dir (f ^ ".txt")))
    | ic ->
        let file = really_input_string ic (in_channel_length ic) in
        content ^ file
  in
  (*
  <a href="%sm=SRC;v=grande-ile-aerien">
  permet de localiser presque toutes les maisons.<br>
  Pour plus de détails, voir les plans cadastraux
  (<a href="%sm=SRC;v=plan-pointe-du-phare">Le Phare</a> et
  <a href="%sm=SRC;v=plan-blainvillais">Blainvillais</a>) ou la
  <a href="%sm=SRC;v=grande-ile">carte de l’île</a>.
  <a mode="wide" caption="Légende de l'image"
     href="%sm=SRC;v=grande-ile">carte de l’île</a>.
  *)
  let tag_a _name attributes children =
    (* if p <> "" or n <> "" we have a person *)
    (* it may appear undes a different spelling as part of <a>xxx</a> *)
    (* or we may have a portrait k <> "" *)
    (* or an image m=IM|IMH|DOC|SRC *)
    (* <a href=m=IM...k=p.oc.n><img src=m=IM...k=p.oc.n></a> *)
    (* assumes that children is a single string *)
    (* which may be an <img src=xxx> *)
    (* TODO m=TT t=xxx p=yyy *)
    (* TODO decode names  p=louis;n=de%20bourbon; *)
    let attr = get_att_list attributes in
    let href = try List.assoc "href" attr with Not_found -> "" in
    let mode = try List.assoc "mode" attr with Not_found -> "" in
    let caption =
      try Lutil.escape (List.assoc "caption" attr) with Not_found -> ""
    in
    let href_attrl = Hutil.split_href href in
    let b = Hutil.get_href_attr "b" href_attrl in
    let m = Hutil.get_href_attr "m" href_attrl in
    let i = Hutil.get_href_attr "i" href_attrl in
    let p = Hutil.get_href_attr "p" href_attrl in
    let n = Hutil.get_href_attr "n" href_attrl in
    let oc = Hutil.get_href_attr "oc" href_attrl in
    let k = Hutil.get_href_attr "k" href_attrl in
    let s = Hutil.get_href_attr "s" href_attrl in
    let v = Hutil.get_href_attr "v" href_attrl in
    let _f = Hutil.get_href_attr "f" href_attrl in
    let t = Hutil.get_href_attr "t" href_attrl in
    if conf.debug > 0 then
      Printf.eprintf "b=%s vs basename=%s\n" b conf.basename;
    if List.mem m skip_m_cmd then ""
    else
      let content = get_child children in
      (* between <a...> and </a> *)
      (* IMPORTANT: the branches that don't involve a person (SRC/DOC
         files, links to another base, image links m=IM;s=...) must be
         decided BEFORE the person lookup. get_real_person raises for
         empty/unknown p/n/i - which is the normal situation for image
         links - and when the whole chain lived inside its try block,
         every image link fell back to plain text: nothing was printed
         or collected in images_in_page, so print_images emitted no
         images on person pages. *)
      if m = "SRC" || m = "DOC" then read_src_file v content
      else if m = "NOTES" then
        (* A NOTES link embedded in flowing text (typically a person's note
           cross-referencing another notes page, e.g.
           <a href="..m=NOTES;f=regates-chausey-1937">Régates de Chausey</a>)
           must render as JUST its anchor text.  It must NOT pull in and
           inline the whole referenced notes file: read_notes_file dumped that
           file's raw HTML/wiki markup (<table>, [[..]], <sup>..) straight into
           the .tex, mixing an unrelated note into the page and producing
           broken LaTeX (the "Missing number" at \end{hgitemize}).  Structural
           notes-page sections are fetched over HTTP at the process_one_line
           level, never through tag_a. *)
        content
      else if m = "D" && t = "V" then
        Format.sprintf "%s\\\\m=D\\&{}t=V\\\\ not available " content
      else if String.lowercase_ascii b <> String.lowercase_ascii conf.basename
      then
        Format.sprintf "%s\\footnote{%s}" content
          (Sutil.replace '&' ';' href |> Sutil.decode |> Lutil.escape)
      else if s <> "" then make_image_str s k content mode caption
      else
        (* person link: the lookup may legitimately fail (hand-typed key,
           no p/n at all). Must not take down the whole page either:
           process_tree_cumul only writes its accumulated result once at
           the end, so an uncaught exception here would silently discard
           everything already rendered. Fall back to plain bold text. *)
        match
          try Some (Hutil.get_real_person base i p n oc content)
          with e ->
            (* logging gated at debug=2 per Henri's local convention *)
            if conf.debug = 2 then
              Printf.eprintf
                "tag_a: lookup failed for p=%s n=%s oc=%s i=%s (%s) - falling \
                 back to plain text\n\
                 %!"
                p n oc i (Printexc.to_string e);
            None
        with
        | Some (fn, sn, ocn, _sp, index_s) ->
            if Sutil.contains content "includegraphics" then
              (* This <a> wraps an <img> (the portrait link inside
                 cellitem's <div>...<a><img></a></div>, with no s= param
                 of its own so it fell through to the person branch):
                 `content` already holds the correctly rendered
                 \includegraphics from get_child's recursion into
                 tag_img. It must be returned as-is, NOT replaced by the
                 person's bold name - the old code shadowed `content`
                 with "sn, fn" and then tested THAT for "includegraphics"
                 (which can never match), so it always fell through to
                 printing the bold name here. cellitem's portrait
                 detection then picked up this bold name as if it were
                 the picture and stacked it above the real name line,
                 duplicating the person's name in every tree cell that
                 has a portrait placeholder. *)
              content
            else
              let test_hl =
                Format.sprintf "(%s, %s%s)" sn fn
                  (if ocn <> 0 then Format.sprintf " (%d)" ocn else "")
              in
              let content =
                Format.sprintf "%s, %s%s" sn fn
                  (if ocn <> 0 then Format.sprintf " (%d)" ocn else "")
              in
              if conf.debug >= 2 then
                Printf.eprintf "tag_a hl test = [%s]\n%!" (norm_hl test_hl);
              if m = "CAL" then content
              else if List.mem (norm_hl test_hl) conf.highlights then
                "{\\hl {\\bf " ^ content ^ "}}"
              else "{\\bf " ^ content ^ "}" ^ index_s
        | None -> "{\\bf " ^ content ^ "}"
  in

  (* <img SRC="%sm=IM;s=grande-ile-aerien-v.jpg"></a> *)
  (* images called with <img = > are displayed "immediately" *)
  (* special treatment for vignettes *)
  let tag_img _name attributes _children =
    let attr = get_att_list attributes in
    let href = try List.assoc "src" attr with Not_found -> "" in
    let href_attrl = Hutil.split_href href in
    let p = Hutil.get_href_attr "p" href_attrl in
    let n = Hutil.get_href_attr "n" href_attrl in
    let oc = Hutil.get_href_attr "oc" href_attrl in
    let i = Hutil.get_href_attr "i" href_attrl in
    let k = Hutil.get_href_attr "k" href_attrl in
    let s = Hutil.get_href_attr "s" href_attrl in
    let str =
      let fn, sn, ocn, index_s =
        try
          let fn, sn, ocn, _sp, index_s =
            Hutil.get_real_person base i p n oc ""
          in
          (fn, sn, ocn, index_s)
        with e ->
          if conf.debug = 2 then
            Printf.eprintf
              "tag_img: lookup failed for p=%s n=%s oc=%s i=%s (%s) - falling \
               back to no person data\n\
               %!"
              p n oc i (Printexc.to_string e);
          ("", "", 0, "")
      in
      (* TODO lower?? *)
      let ocn = if ocn = 0 then "0" else string_of_int ocn in
      let image_label = Format.sprintf "%s.%s.%s" fn ocn sn in
      let vignette = Sutil.contains s "-vignette" || Sutil.contains s "-v." in
      if not vignette then incr image_nbr;
      let img_type =
        if vignette then Vignette
        else if k <> "" then Imagek
        else if s <> "" then Images
        else Portrait
      in
      (* A Portrait's filename must come from the person key (fn.ocn.sn), like
         Imagek - NOT from s, which is empty for a header portrait and gave
         "./images/BASE/.jpg" and a "file not found" that halts LaTeX. *)
      let img_name =
        match img_type with Imagek | Portrait -> image_label | _ -> s
      in
      (* If the person did not resolve (fn/sn empty), image_label is
         meaningless (".0."), so skip rather than emit a broken \includegraphics
         that stops the compile. *)
      if (img_type = Imagek || img_type = Portrait) && fn = "" && sn = "" then (
        if conf.debug > 0 then
          Printf.eprintf "tag_img: skipping unnameable portrait (href=%s)\n%!"
            href;
        index_s)
      else
        (* Canonical portrait/keyed-image file name, exactly as print_image
           builds it on disk and as the who_is_where skeleton records it. *)
        let pf =
          (Sutil.lower img_name |> Sutil.replace '-' '_'
         |> Sutil.replace ' ' '_')
          ^ ".jpg"
        in
        (* Part 1: collect portraits (and keyed person images) for the
           who_is_where skeleton. *)
        if img_type = Portrait || img_type = Imagek then
          used_portraits := (pf, fn, sn, ocn) :: !used_portraits;
        let img_str =
          print_image conf
            ( img_type,
              img_name,
              (!chapter, !section, !subsection, !subsubsection),
              !image_nbr )
        in
        (* PhotoCredits for portraits / keyed images registered in
           who_is_where. Deduplicated by image_id in portrait_recs:
           - individual-page occurrence (NOT in a tree): assign the number
             ch.sec.0 (nb=0), emit a \label so the page resolves, and record it
             as the authoritative (Some number) occurrence - only once, even if
             the individual portrait shows more than once.
           - tree occurrence (in_tree): never number nor label it; just record
             a placeholder (None) if the id has not been seen at all, so a
             person who has NO individual page is still listed later, without a
             page number. *)
        let credit_label =
          if img_type = Portrait || img_type = Imagek then
            match lookup_image_id pf with
            | Some id when id <> 0 ->
                let credit =
                  match Hashtbl.find_opt !dict_credits id with
                  | Some c -> String.trim c
                  | None -> ""
                in
                if !in_tree then (
                  if not (Hashtbl.mem portrait_recs id) then
                    Hashtbl.replace portrait_recs id (None, pf, credit);
                  "")
                else (
                  (* per-page mode: this page's portrait *)
                  page_images := ("portrait", "", credit) :: !page_images;
                  let already_paged =
                    match Hashtbl.find_opt portrait_recs id with
                    | Some (Some _, _, _) -> true
                    | _ -> false
                  in
                  if already_paged then ""
                  else
                    let number =
                      match conf.imagelabels with
                      | 4 ->
                          Format.sprintf "%d.%d.%d.0" !chapter !section
                            !subsection
                      | _ -> Format.sprintf "%d.%d.0" !chapter !section
                    in
                    Hashtbl.replace portrait_recs id (Some number, pf, credit);
                    Format.sprintf "\\label{img_ref_%d.%s}" id number)
            | _ -> ""
          else if (img_type = Images || img_type = Wide) && not !in_tree then
            (* Inline image (<img src="..m=IM;s=xxx.jpg">): number it ch.sec.nb
               like a body photo, emit its \label and its credits record (both
               the global list and the per-page block). image_nbr was already
               incremented above, so it is this image's number. *)
            match lookup_image_id img_name with
            | Some id when id <> 0 ->
                let number =
                  match conf.imagelabels with
                  | 4 ->
                      Format.sprintf "%d.%d.%d.%d" !chapter !section !subsection
                        !image_nbr
                  | _ -> Format.sprintf "%d.%d.%d" !chapter !section !image_nbr
                in
                let credit =
                  match Hashtbl.find_opt !dict_credits id with
                  | Some c -> String.trim c
                  | None -> ""
                in
                let aux_label = Format.sprintf "img_ref_%d.%s" id number in
                photocredits :=
                  (aux_label, id, number, img_name, credit) :: !photocredits;
                page_images := ("photo", number, credit) :: !page_images;
                (* Record this occurrence in dict1's image_occ, exactly as
                   print_images does for grid photos, so mkUpdImgl can resolve
                   the "Présent(e) aussi sur les photos ..." cross-reference for
                   the persons on this inline image. *)
                (match Hashtbl.find_opt !dict1 id with
                | Some (anx_page, desc, fname, key_l, key_l_2, image_occ) ->
                    Hashtbl.replace !dict1 id
                      ( anx_page,
                        desc,
                        fname,
                        key_l,
                        key_l_2,
                        number :: image_occ )
                | None -> ());
                Format.sprintf "{\\raisebox{.6ex}{\\small (%s)}}\\label{%s}"
                  number aux_label
            | _ -> ""
          else ""
        in
        img_str ^ credit_label ^ index_s
    in
    str
  in

  let _print_cell cell =
    match cell with
    | w, s, ty, te, it ->
        Printf.eprintf "(%d, %d, %s, %s, %s) " w s ty
          (Sutil.clean_double_back_slash te)
          (Sutil.clean_double_back_slash it)
  in

  let element =
    match tree with
    | Text s ->
        let s = if s = "\n" then " " else s in
        let s = Sutil.replace_str brace_open_marker "{" s in
        let s = Sutil.replace_str brace_close_marker "}" s in
        (* &nbsp; (and the U+00A0 the HTML parser may have already decoded it
           into) becomes a LaTeX unbreakable space "~". Routed through a
           private-use marker BEFORE escaping - both so the substitution
           happens before Lutil.escape can mangle the '&' into '\&', and so
           escape (which would turn a literal ~ into \textasciitilde) leaves
           the result alone. The marker is restored to ~ afterwards. *)
        let s = Sutil.replace_str "&nbsp;" nbsp_marker s in
        let s = Sutil.replace_str "\xC2\xA0" nbsp_marker s in
        let s = if !in_tex_raw then s else Lutil.escape s in
        Sutil.replace_str nbsp_marker "~" s
    | Element (name, attributes, children) (* as elt *) -> (
        match name with
        | ("u" | "b" | "em" | "tt" | "strong" | "tiny" | "small" | "big") as t
          ->
            let content = get_child children in
            Lutil.simple_tag_1 t content
        (* TODO check here we are terminating something!! *)
        | "i" ->
            let content = get_child children in
            if content <> "" then
              Format.sprintf "\\begin{itshape}{%s}\\end{itshape}\n" content
            else ""
        | "br" -> "\n\n"
        | "sup" ->
            let content = get_child children in
            if content <> "" then Format.sprintf "\\textsuperscript{%s}" content
            else ""
        | "font" ->
            let content = get_child children in
            content
        | "h1" ->
            let content = get_child children in
            if content <> "" then Format.sprintf "\n\n{\\Large %s}\n\n" content
            else ""
        | "h2" ->
            let content = get_child children in
            if content <> "" then Format.sprintf "\n\n{\\large %s}\n\n" content
            else ""
        | "h3" ->
            let content = get_child children in
            (* TODO parametrer ce comportement *)
            (* TODO revoir comportement côté LaTeX *)
            (* TODO this is language dependant !! *)
            (* généraliser aux autres <hn>  </hn> *)
            let str =
              if Sutil.contains content "Bateaux" then "\n\n\\hgbato{Bateaux}"
              else if Sutil.contains content "Occupants" then
                "\n\n\\hgbato{Occupants}"
              else if content <> "" then
                Format.sprintf "\n\n\\textbf{%s}\n\n" content
              else ""
            in
            if content <> "" then str else ""
        | "hr" -> "\n\\noindent\\rule{\\textwidth}{0.4pt}\n"
        | "p" ->
            let content = get_child children in
            if content <> "" then Format.sprintf "\n\n %s" content else ""
        | "table" when Hutil.test_attr attributes "id" "dag" ->
            (* version marker: printed unconditionally so a stale binary
               is immediately visible on stderr *)
            Printf.eprintf "dag translator v4 (portrait+dates on own lines)\n%!";
            (* GeneWeb 7.x renders trees as <table id="dag"> instead of the
               old <bigtree><cell>... markup, so these pages were falling
               into the generic table flattening below and coming out
               scrambled. Translate the dag grid into the same cell model
               <bigtree> feeds to Trees.print_tree:
                 td.dag-bar            -> Vr1 (vertical bar)
                 td > hr.left/right/full -> Hl / Hr / Hc (branch rules)
                 td with content       -> Te (processed normally: person
                                          links, portraits, dates)
                 empty td              -> E
                 colspan               -> cell span, one row per <tr>.
               Cell/row accumulation deliberately mirrors the bigtree
               tags: cells and rows are prepended, and only the row list
               is reversed before print_tree. *)
            let dag_rows = ref [] in
            let dag_row = ref [] in
            (* true if a node subtree contains an <img>: GeneWeb wraps the
               portrait in <div class="text-center"><a><img></a></div>, not
               the "dag-img-slot" class the first version looked for. *)
            let rec node_has_img = function
              | Element ("img", _, _) -> true
              | Element (_, _, ch) -> List.exists node_has_img ch
              | Text _ -> false
            in
            let rec do_rows nodes =
              List.iter
                (fun n ->
                  match n with
                  | Element (("tbody" | "thead"), _, ch) -> do_rows ch
                  | Element ("tr", _, cells) ->
                      dag_row := [];
                      do_cells cells;
                      dag_rows := !dag_row :: !dag_rows
                  | _ -> ())
                nodes
            and do_cells cells =
              List.iter
                (fun c ->
                  match c with
                  | Element (("td" | "th"), attrs, ch) ->
                      let span =
                        match
                          int_of_string_opt (Hutil.get_attr attrs "colspan")
                        with
                        | Some sp when sp > 0 -> sp
                        | _ -> 1
                      in
                      let cell =
                        if
                          Sutil.contains
                            (Hutil.get_attr attrs "class")
                            "dag-bar"
                        then (0, span, "Vr1", "", "", "")
                        else
                          let hr_class =
                            List.fold_left
                              (fun acc n ->
                                match n with
                                | Element ("hr", a, _) ->
                                    Hutil.get_attr a "class"
                                | _ -> acc)
                              "" ch
                          in
                          if hr_class <> "" then
                            let typ =
                              match hr_class with
                              | "left" -> "Hl"
                              | "right" -> "Hr"
                              | _ -> "Hc"
                            in
                            (0, span, typ, "", "", "")
                          else
                            (* A person cell becomes a Te cell with up to
                               three stacked lines:
                                 im  = portrait (its own line, on top)
                                 te  = name
                                 it  = dates (or, for the root, the spouse)
                               The portrait goes in the im field (NOT jammed
                               into te with a \\, which the te cleaning would
                               strip); Trees prepends it with a surviving
                               break. The dates, always wrapped in <bdo>, are
                               routed to the second line so each block stays
                               narrow. The person <span> is flattened first
                               so its inner <a> (name) and <bdo> (dates) can
                               be told apart. When a spouse line is present
                               (a <br>, only the root), the dates stay inline
                               with the name and the spouse takes line two. *)
                            let te, it, im =
                              let seen_br = ref false in
                              let img = ref "" in
                              let dates = ref "" in
                              let ch =
                                List.concat_map
                                  (function
                                    | Element ("span", _, sch) -> sch
                                    | n -> [ n ])
                                  ch
                              in
                              let te, it =
                                List.fold_left
                                  (fun (te, it) n ->
                                    match n with
                                    | Element ("br", _, _) ->
                                        seen_br := true;
                                        (te, it)
                                    | Element ("div", a, dch)
                                      when Sutil.contains
                                             (Hutil.get_attr a "class")
                                             "dag-img-slot"
                                           || List.exists node_has_img dch ->
                                        (* portrait slot -> im field *)
                                        let s =
                                          process_tree_cumul conf base och "" n
                                            (row, col)
                                        in
                                        if String.trim s <> "" then
                                          img := String.trim s;
                                        (te, it)
                                    | Element ("bdo", _, _) when not !seen_br ->
                                        (* main person's dates -> own line *)
                                        let s =
                                          process_tree_cumul conf base och "" n
                                            (row, col)
                                        in
                                        dates := !dates ^ s;
                                        (te, it)
                                    | n ->
                                        let s =
                                          process_tree_cumul conf base och "" n
                                            (row, col)
                                        in
                                        if !seen_br then (te, it ^ s)
                                        else (te ^ s, it))
                                  ("", "") ch
                              in
                              let te, it =
                                if !seen_br then
                                  (String.trim te ^ " " ^ String.trim !dates, it)
                                else (te, !dates)
                              in
                              if conf.debug = 2 then
                                Printf.eprintf
                                  "dag cell: img?%b spouse?%b te=(%s) it=(%s)\n\
                                   %!"
                                  (!img <> "") !seen_br (chop_body 80 te)
                                  (chop_body 80 it);
                              (te, it, !img)
                            in
                            if String.trim (te ^ it ^ im) = "" then
                              (0, span, "E", "", "", "")
                            else (0, span, "Te", te, it, im)
                      in
                      dag_row := cell :: !dag_row
                  | _ -> ())
                cells
            in
            in_tree := true;
            do_rows children;
            in_tree := false;
            Trees.print_tree conf (List.rev !dag_rows)
        | "table" ->
            let content = get_child children in
            content
        | "caption" ->
            (* TODO clarify this <caption> with mode="caption" *)
            let content = get_child children in
            let content = Format.sprintf "\n\\caption{%s}\n" content in
            content
        | "tbody" ->
            (* implicit if no <caption> or <thead> *)
            (* TODO what happens if <caption> ?? *)
            let content = get_child children in
            (* TODO compute the number of columns and their style *)
            (* Ignore <tables> for the time being *)
            content
        | "th" ->
            let content = get_child children in
            content
        | "tr" ->
            let content = get_child children in
            content
        | "td" ->
            let content = get_child children in
            content
        | "ul" ->
            let content = get_child children in
            if content <> "" then
              Format.sprintf "\\begin{hgitemize}\n %s\n\\end{hgitemize}\n"
                content
            else ""
        | "li" ->
            let content = get_child children in
            if content <> "" then Format.sprintf "\\item{}{%s}" content else ""
        | "span" ->
            (* look for potential TeX code *)
            (* <span style="display:none" mode="tex">\index{Gelin, Zacharie}</span> *)
            (* or \highlight *)
            (* <span style="display:none" mode="highlight">sn fn%if;(oc != "0") (oc)%end;</span> *)
            (* or instruction for display next image *)
            (* <span style="display:none" mode="caption">Caption</span> applied to the next image *)
            (* children is a single string of TeX *)
            (* % might not be there (old format) *)
            let attr_mode = Hutil.get_attr attributes "mode" in
            (* content is literal raw LaTeX only inside mode="tex" spans;
               everywhere else it's ordinary GeneWeb text and must be
               escaped - which the Text node now does by default. *)
            let saved_raw = !in_tex_raw in
            if attr_mode = "tex" then in_tex_raw := true;
            let content = get_child children in
            in_tex_raw := saved_raw;
            let display_none =
              Hutil.test_attr attributes "style" "display:none"
            in
            let mode =
              match attr_mode with
              | "tex" -> "tex"
              | "highlight" -> "highlight"
              | "wide" -> "wide"
              | "a_ref" -> "a_ref"
              | _ -> ""
            in
            let str =
              if display_none then
                match mode with
                | "tex" ->
                    (* extract TeX command from content *)
                    if String.length content > 3 then
                      (* notes stored in GeneWeb base must use [ ] instead of { }
                       because GeneWeb's wiki renderer treats { } as highlight delimiters.
                       [ ] survive the renderer and are converted here to { } for LaTeX. *)
                      (* legacy: notes written with [ instead of { *)
                      let content = Sutil.replace '[' '{' content in
                      let content = Sutil.replace ']' '}' content in
                      let reg1 = Str.regexp {|{width=\(.*\)}|} in
                      if Str.string_match reg1 content 0 then
                        let xxyy = Str.matched_group 1 content in
                        let new_s = "[width=" ^ xxyy ^ "]" in
                        Str.global_replace reg1 new_s content
                      else content
                    else content
                | "highlight" ->
                    (* highlight content *)
                    (* attention, \\textbf{{\\hl xxxx}} ne fonctionne pas *)
                    if List.mem (norm_hl content) conf.highlights then
                      Format.sprintf "\\bf {\\hl %s}" content
                    else content
                | "caption" ->
                    caption := content;
                    ""
                | _ -> ""
              else if mode = "a_ref" then
                (* <span mode="a_ref" gw2w="which" gw2sn="snxx"
                     gw2fn="fnxx" gw2oc="ocxx" gw2al="alxx">content</span> *)
                (* this mode allows the template code to pass parameters to mkTex *)
                let hl, str =
                  try
                    let _w = Hutil.get_attr attributes "gw2w" in
                    let sn = Hutil.get_attr attributes "gw2sn" in
                    let fn = Hutil.get_attr attributes "gw2fn" in
                    let oc = Hutil.get_attr attributes "gw2oc" in
                    let _al = Hutil.get_attr attributes "gw2al" in
                    let fn, sn, oc, _sp, index_l =
                      Hutil.get_real_person base "" fn sn oc ""
                    in
                    let test_hl =
                      Format.sprintf "%s, %s%s" sn fn
                        (if oc <> 0 then Format.sprintf " (%d)" oc else "")
                    in
                    if conf.debug >= 2 then
                      Printf.eprintf "a_ref hl test = [%s]\n%!"
                        (norm_hl test_hl);
                    (List.mem (norm_hl test_hl) conf.highlights, index_l)
                  with e ->
                    if conf.debug = 2 then
                      Printf.eprintf
                        "a_ref: lookup failed (%s) - falling back to plain text\n\
                         %!"
                        (Printexc.to_string e);
                    (false, "")
                in
                (* highlight -> bold AND yellow, like tag_a and the highlight
                   span; without the \bf a highlighted a_ref name (e.g. in a
                   descendants list) stayed in normal weight. *)
                (if hl then Format.sprintf "{\\hl {\\bf %s}}" content
                 else content)
                ^ str
              else content
            in
            str
        | "div" ->
            (* <div class="container" style="column-count:2;column-gap:50px"> *)
            (* <div class="column"> *)
            (* <div class="row"> *)
            let clas = Hutil.get_attr attributes "class" in
            let sty = Hutil.get_attr attributes "style" in
            let sty = String.split_on_char ';' sty in
            let sty =
              List.map
                (fun s ->
                  let p = String.split_on_char ':' s in
                  let len = List.length p in
                  ( (if len > 0 then List.nth p 0 else ""),
                    if len > 1 then List.nth p 1 else "" ))
                sty
            in
            let cols =
              try
                try int_of_string (List.assoc "column-count" sty)
                with Failure _ -> 0
              with Not_found -> 0
            in
            let tabl =
              if Sutil.contains clas "columns" then (0, 0) else (row, col)
            in
            let content =
              List.fold_left
                (fun acc c ->
                  acc ^ process_tree_cumul conf base och cumul c tabl)
                "" children
            in
            if Sutil.contains clas "container" && cols > 1 then
              Format.sprintf "\n\\begin{multicols}{%d}\n%s\n\\end{multicols}\n"
                cols content
            else content
        (* Trees ********* NON REENTRANT !! ********** *)
        (* <tables> in trees dont work !!              *)
        | "bigtree" ->
            (* run with -debug 2 to dump the raw cell tree so the exact
               person-cell markup (portrait / dates / br) can be seen *)
            if conf.debug = 2 then (
              Printf.eprintf "==== BIGTREE RAW DUMP BEGIN ====\n%!";
              dump children 0;
              Printf.eprintf "==== BIGTREE RAW DUMP END ====\n%!");
            new_tree := [];
            new_row := [];
            in_tree := true;
            let _ = continue "" children in
            in_tree := false;
            if !new_row <> [] then new_tree := !new_row :: !new_tree;
            Trees.print_tree conf (List.rev !new_tree)
        | "cell" ->
            if !c_typ <> "" || !c_txt <> "" || !c_item <> "" || !c_img <> ""
            then
              new_row :=
                (!c_width, !c_span, !c_typ, !c_txt, !c_item, !c_img) :: !new_row;
            c_width := 0;
            let span = Hutil.get_attr attributes "colspan" in
            (c_span := try int_of_string span with Failure _ -> 1);
            (* TODO undestand why some span are -1 *)
            if !c_span = -1 then c_span := 1;
            c_typ := "";
            c_txt := "";
            c_item := "";
            c_img := "";
            continue "" children
        | "celltext" ->
            c_typ := "Te";
            c_txt := get_child children;
            continue "" children
        | "cellitem" ->
            (* A person cell becomes up to three stacked lines:
                 im  = portrait (its own line, on top)
                 te  = name
                 it  = dates (or, for the root, the spouse line)
               The portrait goes in the im field (NOT jammed into te with
               a \\, which the te cleaning would strip); Trees prepends it
               with a surviving break. Dates, always wrapped in <bdo>, go
               to the second line so each block stays narrow. The person
               <span> is flattened first so its inner <a> (name) and <bdo>
               (dates) can be told apart. A spouse line (after a top-level
               <br>, in couples / descendant trees) takes a further line;
               dates always get their own line either way.
               GeneWeb wraps the portrait in <div>...<a><img></a></div>
               (no "dag-img-slot" class), so detect it by looking for an
               <img> anywhere in the subtree. *)
            let rec node_has_img = function
              | Element ("img", _, _) -> true
              | Element (_, _, ch) -> List.exists node_has_img ch
              | Text _ -> false
            in
            let seen_br = ref false in
            let img = ref "" in
            let dates = ref "" in
            let sp_name = ref "" in
            let sp_dates = ref "" in
            let ch =
              List.concat_map
                (function Element ("span", _, sch) -> sch | n -> [ n ])
                children
            in
            (* Collect, separately: the main person's name and dates, and (after
               a top-level <br>, in couples) the spouse's name and dates. *)
            let te =
              List.fold_left
                (fun te nd ->
                  match nd with
                  | Element ("br", _, _) ->
                      seen_br := true;
                      te
                  | Element ("div", a, dch)
                    when Sutil.contains (Hutil.get_attr a "class")
                           "dag-img-slot"
                         || List.exists node_has_img dch ->
                      let s =
                        process_tree_cumul conf base och "" nd (row, col)
                      in
                      if String.trim s <> "" then img := String.trim s;
                      te
                  | Element ("bdo", _, _) ->
                      let s =
                        process_tree_cumul conf base och "" nd (row, col)
                      in
                      if !seen_br then sp_dates := !sp_dates ^ s
                      else dates := !dates ^ s;
                      te
                  | nd ->
                      let s =
                        process_tree_cumul conf base och "" nd (row, col)
                      in
                      if !seen_br then (
                        sp_name := !sp_name ^ s;
                        te)
                      else te ^ s)
                "" ch
            in
            (* Build a "name dates" unit via \gwpers{name}{dates} (auto-defined
               once by trees.ml): it measures name+dates against the cell width
               and, only if they don't fit, forces the dates onto their own line
               below the (still-wrappable) name - so a wide cell stays on one
               line, a tight one drops the dates cleanly instead of leaving them
               stuck to the surname. Dates are \mbox'd inside so the year range
               never breaks. A single backslash + brace args survive the te/it
               cleaning (like {\bf ..} and \includegraphics{..} do). The main
               person is te, the spouse it - a forced break separates the two. *)
            let unit nm dt =
              let nm = String.trim nm and dt = String.trim dt in
              if nm <> "" && dt <> "" then "\\gwpers{" ^ nm ^ "}{" ^ dt ^ "}"
              else if nm <> "" then nm
              else if dt <> "" then "\\mbox{" ^ dt ^ "}"
              else ""
            in
            c_typ := "Te";
            c_txt := unit te !dates;
            c_item := unit !sp_name !sp_dates;
            c_img := !img;
            continue "" children
        | "rule-left" ->
            c_typ := "Hl";
            continue "" children
        | "rule-right" ->
            c_typ := "Hr";
            continue "" children
        | "rule-fullcell" ->
            c_typ := "Hc";
            continue "" children
        | "vbar" ->
            c_typ := "Vr1";
            continue "" children
        | "emptycell" ->
            c_typ := "E";
            continue "" children
        | "newline" ->
            new_row :=
              (!c_width, !c_span, !c_typ, !c_txt, !c_item, !c_img) :: !new_row;
            new_tree := !new_row :: !new_tree;
            new_row := [];
            c_typ := "";
            c_txt := "";
            c_item := "";
            c_img := "";
            continue "" children
        | "image" ->
            c_typ := "Im";
            (* c_img is a bare filename, not prose text - keep it raw *)
            let saved = !in_tex_raw in
            in_tex_raw := true;
            c_img := get_child children;
            in_tex_raw := saved;
            continue "" children
        (* end trees ***************************** *)
        | name when List.mem name dummy_tags_0 -> continue cumul children
        | name when List.mem name dummy_tags_1 -> ""
        | name when List.mem name dummy_tags_2 -> ""
        | name when List.mem name dummy_tags_3 -> ""
        (* cumul is handled by these two tag functions *)
        | "a" -> tag_a name attributes children
        | "img" -> tag_img name attributes children
        | _ ->
            if not (List.mem name !missing_tags) then (
              Printf.eprintf "Missing tag: %s\n" name;
              missing_tags := name :: !missing_tags);
            "")
  in
  cumul ^ element

(* Protect { and } everywhere in body before HTML parsing.
   The Markup HTML parser discards { and } since they are not valid HTML.
   We replace them with placeholder marker strings before parsing, then
   restore them uniformly at every Text node in process_tree_cumul.
   This covers both hand-written LaTeX inside <span mode="tex"> spans and
   bare LaTeX mixed with HTML tags (e.g. content pulled in via
   <x Input file>), which is not wrapped in any span at all.

   NB: the markers (brace_open_marker/brace_close_marker, defined above
   near in_tex_raw) must NOT contain a NUL byte (\x00): the HTML5
   tokenization spec mandates that every literal NUL in the input be
   replaced before parsing even starts, so a NUL-based marker silently
   disappears and can never be matched back afterwards. We use two
   Private Use Area codepoints instead, which the parser treats as
   ordinary text. *)
let protect_tex_braces body =
  let buf = Buffer.create (String.length body) in
  String.iter
    (fun c ->
      match c with
      | '{' -> Buffer.add_string buf brace_open_marker
      | '}' -> Buffer.add_string buf brace_close_marker
      | c -> Buffer.add_char buf c)
    body;
  Buffer.contents buf

let process_html conf base och body =
  if Sutil.contains body "Matignonxxxx" then
    Printf.eprintf "\nBody:\n %s\n"
      (String.sub body 0 (min (String.length body) 100));
  let open Markup in
  (* protect { and } in tex spans before the HTML parser discards them *)
  let body = protect_tex_braces body in
  (* ~context:`Document is essential: for a fragment (e.g. an <x Input>
     block like <a>..</a><em>..</em>text), Markup's auto-detection parses
     in fragment mode, yielding the nodes as a SEQUENCE of top-level
     trees - and Markup.tree consumes only the FIRST one, silently
     dropping every sibling after it (the <em>, following text, <br>,
     next lines...). Document context wraps everything in html/body, so
     the single root really contains the whole block. html/body/head are
     already handled by dummy_tags_0/dummy_tags_3 in the walker. *)
  let tree =
    body |> string
    |> parse_html ~context:`Document
    |> signals
    |> tree
         ~text:(fun ss -> Text (String.concat "" ss))
         ~element:(fun (_, name) attributes children ->
           Element (name, attributes, children))
  in
  (* debug: show exactly what the parser built and what the walk returned,
     so missing output can be blamed on either the tree or the walker.
     Run with -debug 1 (or <x Debug 1>). *)
  if conf.debug > 0 then (
    Printf.eprintf "process_html: input (%s)\n" (chop_body 300 body);
    (match tree with
    | Some (Element (name, _a, children)) ->
        Printf.eprintf "process_html: tree root=%s\n" name;
        dump children 0
    | Some (Text s) -> Printf.eprintf "process_html: tree=text (%s)\n" s
    | None -> Printf.eprintf "process_html: tree=none\n");
    flush stderr);
  (* process_tree_cumul only ever writes its result once, at the end, so any
     uncaught exception anywhere in the walk (most likely a hand-typed
     person reference that doesn't resolve) would otherwise discard the
     entire page silently. tag_a/tag_img/a_ref already guard their own
     lookups; this is a last-resort net for anything else. *)
  let content =
    try
      match tree with
      | Some tree -> process_tree_cumul conf base och "" tree (0, 0)
      | _ -> "bad tree"
    with e ->
      Printf.eprintf
        "process_html: uncaught exception during tree walk (%s) - output for \
         this block may be incomplete\n\
         %!"
        (Printexc.to_string e);
      ""
  in
  if conf.debug > 0 then (
    Printf.eprintf "process_html: output (%s)\n" (chop_body 300 content);
    flush stderr);
  let content = Lutil.guillemets_latex content in
  output_string och content

let bad_code c = c >= 400

let mark_section och =
  output_string och
    (Format.sprintf "\nsectionmark %d.%d.%d\n" !chapter !section !subsection)

(* <y title="...">: emit a heading at the current section level, same level
   logic as the <a|b> person-entry case in process_one_line. Only a line
   that actually carries a title attribute triggers this - anything else
   (href=..., or no title at all) stays a genuine no-op. Tolerates spacing
   around = and either quote style. Shared between process_one_line (for
   the main file) and one_command's Input handler (for included files),
   since both need to recognize <y ...> the same way. *)
let do_y_line och line =
  let title =
    let try_re re =
      try
        ignore (Str.search_forward re line 0);
        Some (Str.matched_group 1 line)
      with Not_found -> None
    in
    let re_dq = Str.regexp {|title[ \t]*=[ \t]*"\([^"]*\)"|} in
    let re_sq = Str.regexp {|title[ \t]*=[ \t]*'\([^']*\)'|} in
    match try_re re_dq with
    | Some t -> t
    | None -> ( match try_re re_sq with Some t -> t | None -> "")
  in
  if title = "" then (if not !gwtest then output_string och "")
  else
    let title_tex = Lutil.escape title in
    let sec =
      match !current_level with
      | 0 -> ""
      | 1 ->
          incr section;
          mark_section och;
          ""
      | 2 ->
          incr subsection;
          mark_section och;
          "sub"
      | 3 ->
          incr subsubsection;
          mark_section och;
          "subsub"
      | _ -> "subsubsub"
    in
    if not !gwtest then
      output_string och (Format.sprintf "\\%ssection{%s}\n" sec title_tex)

(* <x Cmd param>remain *)
(*       i     j       *)
let rec one_command conf base och line =
  Printf.eprintf ".";
  flush stderr;
  let get_float_value line param default =
    let on_off = param = "off" || param = "Off" in
    match on_off with
    | true -> (true, default)
    | false -> (
        (* Tolerate a trailing unit suffix, e.g. "-1.5cm" -> -1.5:
           Float.of_string chokes on the "cm" and used to silently fall
           back to the default (0.0), so "Offset -1.5cm" was a no-op. The
           length unit itself is taken from conf.unit downstream. *)
        let num =
          let n = String.length param in
          let rec cut k =
            if
              k > 0
              &&
              let c = param.[k - 1] in
              (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
            then cut (k - 1)
            else k
          in
          String.sub param 0 (cut n)
        in
        ( false,
          try Float.of_string num
          with Failure _ ->
            Printf.eprintf "Bad param %s\n" line;
            default ))
  in
  let get_int_value line param default =
    let on_off = param = "off" || param = "Off" in
    match on_off with
    | true -> (true, default)
    | false ->
        ( false,
          try int_of_string param
          with Failure _ ->
            Printf.eprintf "Bad param %s\n" line;
            default )
  in

  let len = String.length line in
  let line, len =
    if line.[len - 1] = '\n' then (String.sub line 0 (len - 1), len - 1)
    else (line, len)
  in
  let j = try String.index_from line 0 '>' with Not_found -> -1 in
  (* i = separator between cmd and param: the first space INSIDE the tag,
     i.e. before the closing '>'. The old code took the first space
     anywhere in the line, so on <x Cmd>text with spaces the space found
     was AFTER '>', giving i > j: cmd absorbed '>text' and String.sub got
     a negative length (Invalid_argument "String.sub / Bytes.sub"). If
     the tag has no space, fall back to '>' itself so cmd ends there. *)
  let i =
    let sp = try String.index_from line 3 ' ' with Not_found -> -1 in
    if sp <> -1 && (j = -1 || sp < j) then sp else j
  in
  let cmd = if i > 3 then String.sub line 3 (i - 3) else "" in
  let param =
    (if i > 0 && i < len - 2 && j > 0 && j < len && j > i + 1 then
       String.sub line (i + 1) (j - i - 1)
     else "")
    (* NB: the old "else "" |> String.trim" only ever trimmed the empty
       string - precedence - so param was never actually trimmed *)
    |> String.trim
  in
  if cmd = "" then Printf.eprintf "Bad command: %s\n" line;
  let remain =
    if j > 0 && j < len - 1 then String.sub line (j + 1) (len - j - 1) else ""
  in
  let out c param =
    output_string och (Format.sprintf "\\%s{%s}%s\n" c param remain)
  in
  if conf.debug = 2 then
    Printf.eprintf "Cmd: %s, param: %s, remain: %s\n" cmd param remain;
  match cmd with
  | "Arbres" | "Trees" ->
      let arbres = param = "on" || param = "On" in
      if arbres then
        {
          conf with
          imgwidth = (if arbres then 1.5 else imgwidth_default);
          portraitwidth = (if arbres then 1.5 else portraitwidth_default);
          arbres;
        }
      else
        {
          conf with
          imgwidth = imgwidth_default;
          portraitwidth = portraitwidth_default;
          arbres;
        }
  | "BaseVersion" ->
      let bname =
        if String.sub !basename (String.length !basename - 4) 4 = "-new" then
          String.sub !basename 0 (String.length !basename - 4)
        else !basename
      in
      let bdir = Filename.concat !bases (bname ^ ".gwb") in
      let reorg =
        Sys.file_exists
          (!bases // (bname ^ ".gwb") // "config" // (bname ^ ".gwf"))
      in
      (* Fonction pour convertir le temps en un format lisible *)
      let format_time time =
        let tm = Unix.localtime time in
        Printf.sprintf "%04d-%02d-%02d à %02dh%02d" (tm.tm_year + 1900)
          (tm.tm_mon + 1) tm.tm_mday tm.tm_hour tm.tm_min
      in
      (try
         let stats = Unix.stat bdir in
         let access_time = stats.st_atime in
         output_string och
           (Format.sprintf
              "Le dernier accès à la base \\textbf{%s} (mode : %s) a eu lieu \
               le: %s"
              bname
              (if reorg then "reorg" else "legacy")
              (format_time access_time))
       with Unix.Unix_error (err, _, _) ->
         output_string och
           (Format.sprintf "Erreur: %s\n" (Unix.error_message err)));
      conf
  (* TODO recode using make_conf *)
  | "Chapter" ->
      out "chapter" param;
      incr chapter;
      image_nbr := if conf.imagelabels > 1 then 0 else conf.imagelabels;
      current_level := 1;
      section := 0;
      subsection := 0;
      subsubsection := 0;
      mark_section och;
      conf
  | "ClipMode" ->
      (* Two-page trees via clip-a-single-layout (default on) instead of
         splitting the cell model. Requires \usepackage{adjustbox}. Off falls
         back to the old split path. *)
      Trees.clip_mode := param = "on" || param = "On";
      conf
  | "ClipOverlap" ->
      (* How far (in conf.unit, cm) each clipped page reaches past the fold so
         a name/portrait on the cut stays readable on both pages. *)
      let _off, value = get_float_value line param 1.0 in
      Trees.clip_overlap := value;
      conf
  | "ClipEnlarge" ->
      (* Extra width (conf.unit, cm) each window may gain on its fold side,
         spilling into the page margin. *)
      let _off, value = get_float_value line param 0.0 in
      Trees.clip_enlarge := value;
      conf
  | "ClipOffset" ->
      (* Shift the fold off the tree centre (conf.unit, cm): grow the left half
         and shrink the right by this amount (negative reverses). *)
      let _off, value = get_float_value line param 0.0 in
      Trees.clip_fold := value;
      conf
  | "ClipShiftLeft" ->
      let _off, value = get_float_value line param 0.0 in
      Trees.clip_shift_l := value;
      conf
  | "ClipShiftRight" ->
      let _off, value = get_float_value line param 0.0 in
      Trees.clip_shift_r := value;
      conf
  | "ClipPad" ->
      (* Margin (conf.unit, cm) on BOTH sides of the saved tree box so edge
         names that overflow their column are not shaved off by the clip. *)
      let _off, value = get_float_value line param 1.5 in
      Trees.clip_pad_l := value;
      Trees.clip_pad_r := value;
      conf
  | "ClipPadLeft" ->
      let _off, value = get_float_value line param 0.0 in
      Trees.clip_pad_l := value;
      conf
  | "ClipPadRight" ->
      let _off, value = get_float_value line param 1.5 in
      Trees.clip_pad_r := value;
      conf
  | "ClipTick" ->
      (* Length (conf.unit, cm) of the centre fold registration ticks; 0 off. *)
      let _off, value = get_float_value line param 0.35 in
      Trees.clip_tick := value;
      conf
  | "Shrink" ->
      (* Uniform scale factor for the whole tree (\scalebox); 1.0 = off. Scales
         text, rules, columns and spacing together to fit an oversized tree in
         the page, without the reflow FontSize causes. Keeps the clipping
         windows one page each. E.g. <x Shrink 0.85>. *)
      let _off, value = get_float_value line param 1.0 in
      Trees.tree_scale := value;
      conf
  | "CollectImages" ->
      { conf with collectimages = param = "on" || param = "On" }
  | "ColSep" ->
      let _off, value = get_float_value line param colsep_default in
      { conf with colsep = value }
  | "Columns" ->
      (* Set the text-column MODE for the bodies of following <a> ancestry
         links: N>=2 flows each body (below its full-width section title) into
         N columns; 1 turns it off. The <a> handler in process_one_line does
         the actual \begin/\end{multicols} around each body, so it is always
         balanced and local to one link. Requires \usepackage{multicol}. *)
      let _off, n = get_int_value line param 1 in
      multicols_n := if n > 1 then n else 1;
      conf
  | "Debug" ->
      let _off, value = get_int_value line param 0 in
      { conf with debug = value }
  | "Defaults" ->
      {
        conf with
        treemode = 1;
        (* formatting *)
        unit = "cm";
        textwidth = textwidth_default;
        textheight = textheight_default;
        margin = margin_default;
        colsep = colsep_default;
        rulethickns = rulethickns_default;
        fontsize = "";
        imgwidth = imgwidth_default;
        vignwidth = vignwidth_default;
        portraitwidth = imgwidth_default;
        sideways = false;
        twopages = false;
        double = false;
        split = 0;
        (* mkTex *)
        arbres = true;
        collectimages = true;
        sectiononatag = true;
        highlights = [];
        hrule = true;
        imagelabels = 3;
        nbimgperline = 3;
        offset = false;
        wide = false;
        hoffset = 0.0;
        voffset = 0.0;
      }
  | "DoubleCells" -> { conf with double = param = "on" || param = "On" }
  | "DumpConfig" ->
      dump_conf conf;
      conf
  | "Expand" ->
      let _off, value = get_int_value line param 0 in
      { conf with expand = value }
  | "FontSize" ->
      {
        conf with
        fontsize =
          (if param = "off" || param = "Off" || param = "" then "" else param);
      }
  | "GeneWebCommit" ->
      let branch = Gwversion.branch in
      let src = Gwversion.src in
      let commit_id = Gwversion.commit_id in
      let commit_date = Gwversion.commit_date in
      let compil_date = Gwversion.compil_date in
      output_string och
        (Format.sprintf
           {|
\textbf{GeneWeb} data:
\begin{itemize}
\item branch: %s
\item src: %s
\item commit id: %s
\item commit date: %s
\item compil date: %s
\end{itemize}
|}
           branch src commit_id commit_date compil_date);
      conf
  | "HighLight" ->
      (* <x HighLight fn, sn, oc>  (oc optional, present only if <> 0).
         A person is rendered in different word orders depending on the page
         ("fn sn", "sn fn", "sn, fn (oc)"), so we store EVERY acceptable order
         as a normalised key and a person matches if its rendered name equals
         any of them:
           fn sn, sn fn, and - when oc is given - fn sn oc, sn fn oc.
         Backward compatible: a parameter with no comma is treated as a plain
         name and both word orders are stored (old behaviour, order-free). *)
      if param = "off" || param = "Off" then { conf with highlights = [] }
      else
        let forms =
          if String.contains param ',' then
            let part i =
              match List.nth_opt (String.split_on_char ',' param) i with
              | Some s -> String.trim s
              | None -> ""
            in
            let fn = part 0 and sn = part 1 in
            let oc = part 2 in
            if oc <> "" && oc <> "0" then
              (* oc given: keep ONLY the oc-qualified forms, so the highlight
                 targets that one homonym and does not also match the oc=0
                 person, whose rendered test_hl never carries an "(oc)". *)
              [ fn ^ " " ^ sn ^ " " ^ oc; sn ^ " " ^ fn ^ " " ^ oc ]
            else [ fn ^ " " ^ sn; sn ^ " " ^ fn ]
          else
            let words =
              String.split_on_char ' ' param |> List.filter (fun x -> x <> "")
            in
            [ String.concat " " words; String.concat " " (List.rev words) ]
        in
        let keys = List.map norm_hl forms in
        if conf.debug >= 2 then
          Printf.eprintf "HighLight: keys = [%s]\n%!" (String.concat " | " keys);
        { conf with highlights = keys @ conf.highlights }
  | "Hrule" -> { conf with hrule = param = "on" || param = "On" }
  | "ImageLabels" ->
      let _off, value = get_int_value line param 3 in
      { conf with imagelabels = value }
  | "ImgWidth" ->
      let _off, value = get_float_value line param imgwidth_default in
      { conf with imgwidth = value }
  | "Incr" -> (
      let param = String.trim param in
      match param with
      | "Chapter" ->
          incr chapter;
          section := 0;
          subsection := 0;
          subsubsection := 0;
          conf
      | "Section" ->
          incr section;
          subsection := 0;
          subsubsection := 0;
          conf
      | "SubSection" ->
          incr subsection;
          subsubsection := 0;
          conf
      | "SubSubSection" ->
          incr subsubsection;
          conf
      | _ ->
          Printf.eprintf "Bad param: %s\n" line;
          conf)
  | "Input" ->
      let param = Sutil.replace_str "%%%LIVRES%%%" !livres param in
      let param = Sutil.replace_str "%%%GW2L_DIST%%%" !gw2l_dist param in
      let param = Sutil.replace_str "%%%PASSWD%%%" !passwd param in
      let param = Sutil.replace_str "%%%BASE%%%" !basename param in
      let ic = open_in param in
      if Filename.check_suffix param ".tex" then (
        (* Pure LaTeX (macros, preambles, comments) - dump verbatim,
           untouched by escaping, HTML parsing, or command dispatch. *)
        let buf = Buffer.create 4096 in
        (try
           while true do
             let line = input_line ic |> Sutil.strip_nl in
             let line = Sutil.replace_str "%%%LIVRES%%%" !livres line in
             let line = Sutil.replace_str "%%%GW2L_DIST%%%" !gw2l_dist line in
             let line = Sutil.replace_str "%%%BASE%%%" !basename line in
             Buffer.add_string buf (strip_tr_sp line);
             Buffer.add_char buf '\n'
           done
         with End_of_file -> close_in ic);
        output_string och (Buffer.contents buf);
        conf)
      else
        (* Anything else (.txt, ...) is GeneWeb-authored content: <x ...>
           and <y ...> command lines are dispatched exactly like in the
           main file (so <x HighLight ...>, <y title="...">, etc. work
           inside included files too), and everything else is buffered
           and flushed through process_html - which resolves <a>/<em>/
           <br>/<p> tags and escapes plain text - each time a command
           line interrupts it, so output stays in original file order. *)
        let conf_ref = ref conf in
        let pending = Buffer.create 4096 in
        let flush_pending () =
          if Buffer.length pending > 0 then (
            process_html !conf_ref base och (Buffer.contents pending);
            Buffer.clear pending)
        in
        (try
           while true do
             let line = input_line ic |> Sutil.strip_nl in
             let line = Sutil.replace_str "%%%LIVRES%%%" !livres line in
             let line = Sutil.replace_str "%%%GW2L_DIST%%%" !gw2l_dist line in
             let line = Sutil.replace_str "%%%BASE%%%" !basename line in
             let line = strip_tr_sp line in
             if String.length line >= 2 && line.[0] = '<' && line.[1] = 'x' then (
               flush_pending ();
               conf_ref := one_command !conf_ref base och line)
             else if String.length line >= 2 && line.[0] = '<' && line.[1] = 'y'
             then (
               flush_pending ();
               do_y_line och line)
             else (
               Buffer.add_string pending line;
               Buffer.add_char pending '\n')
           done
         with End_of_file -> close_in ic);
        flush_pending ();
        !conf_ref
  | "LaTeX" ->
      output_string och (param ^ "\n");
      conf
  | "NbImgPerLine" ->
      let _off, value = get_int_value line param 3 in
      {
        conf with
        nbimgperline = value;
        imgwidth = conf.textwidth /. Float.of_int value;
      }
  | "NewPage" ->
      output_string och "\\newpage";
      conf
  | "Hoffset" ->
      let off, value = get_float_value line param vignwidth_default in
      { conf with offset = off; hoffset = value }
  | "Voffset" ->
      let off, value = get_float_value line param vignwidth_default in
      { conf with offset = off; voffset = value }
  | "Offset" ->
      let off, value = get_float_value line param 0.0 in
      { conf with offset = off; hoffset = value; voffset = 0.0 }
  | "PortraitFill" ->
      (* Height (conf.unit, cm) of the connector bar that fills a name-only
         person's empty portrait slot when its row has portraits; 0 = off. *)
      let _off, value = get_float_value line param 0.0 in
      Trees.portrait_fill := value;
      conf
  | "PortraitWidth" ->
      let _off, value = get_float_value line param imgwidth_default in
      { conf with portraitwidth = value }
  | "Print" ->
      output_string och param;
      conf
  | "PrintConfig" ->
      output_string och (print_conf conf);
      conf
  | "PhotoCredits" ->
      (* Two modes:
         - "on" (or "page"): per-page credits. A small block is emitted at the
           end of each personal page; no marker, no post-pass.
         - "off": turn per-page credits off.
         - no parameter: the old global chapter. Drop a marker where the table
           should appear; the mkPhotoCredits post-pass, run after the first
           pdflatex, replaces it with the page-grouped list. *)
      (match String.lowercase_ascii param with
      | "on" | "page" -> per_page_credits := true
      | "off" -> per_page_credits := false
      | _ -> output_string och (Sutil.photocredits_marker ^ "\n"));
      conf
  | "ShowNoCredits" ->
      (* When on, the PhotoCredits table is followed by a separate list of the
         used photos that have no credit yet. Recorded in the .pcredits header
         and honoured by the mkPhotoCredits post-pass. *)
      show_no_credits := param = "on" || param = "On";
      conf
  | "Reset" -> (
      let param = String.trim param in
      match param with
      | "Chapter" ->
          chapter := 0;
          section := 0;
          subsection := 0;
          subsubsection := 0;
          conf
      | "Section" ->
          section := 0;
          subsection := 0;
          subsubsection := 0;
          conf
      | "SubSection" ->
          subsection := 0;
          subsubsection := 0;
          conf
      | "SubSubSection" ->
          subsubsection := 0;
          conf
      | _ -> conf)
  | "SamePage" -> { conf with samepage = param = "on" || param = "On" }
  | "Section" ->
      out "section" param;
      incr section;
      image_nbr := if conf.imagelabels > 2 then 0 else !image_nbr;
      current_level := 2;
      subsection := 0;
      subsubsection := 0;
      mark_section och;
      conf
  | "Sideways" ->
      {
        conf with
        sideways = param = "on" || param = "On";
        textwidth = textwidth_default;
        textheight = textheight_default;
      }
  | "Split" ->
      let _off, value = get_int_value line param 0 in
      { conf with split = value }
  | "SubSection" ->
      out "subsection" param;
      incr subsection;
      image_nbr := if conf.imagelabels > 3 then 0 else !image_nbr;
      current_level := 3;
      subsubsection := 0;
      mark_section och;
      conf
  | "SubSubSection" ->
      out "subsubsection" param;
      incr subsubsection;
      image_nbr := if conf.imagelabels > 4 then 0 else !image_nbr;
      current_level := 4;
      mark_section och;
      conf
  | "TextHeight" ->
      let _off, value = get_float_value line param textheight_default in
      { conf with textheight = value }
  | "TextWidth" ->
      let _off, value = get_float_value line param textwidth_default in
      { conf with textwidth = value }
  | "TreeMode" ->
      let _off, value = get_int_value line param 0 in
      { conf with treemode = value }
  | "TwoPages" -> { conf with twopages = param = "on" || param = "On" }
  | "TreeNewPage" ->
      (* Start each split tree half on its own page (default on). Kept as a
         Trees-module knob so config.ml need not change. Turn off to let the
         first half share a page with a preceding section title. *)
      Trees.tree_newpage := param = "on" || param = "On";
      conf
  | "MidPoint" ->
      (* Where to draw the fold star: top | bottom | both | off | auto. *)
      Trees.clip_midpoint := String.lowercase_ascii (String.trim param);
      conf
  | "ShowBoxes" ->
      (* Frame cells, images and clipped windows with \fbox to tune layout. *)
      Trees.show_boxes := param = "on" || param = "On";
      conf
  | "Unit" -> { conf with unit = param }
  | "Version" ->
      output_string och (Sutil.version ^ "\n");
      conf
  | "VignWidth" ->
      let _off, value = get_float_value line param vignwidth_default in
      { conf with vignwidth = value }
  | "WideImages" ->
      {
        conf with
        imgwidth =
          (if param = "on" || param = "On" then conf.textwidth
           else imgwidth_default);
        wide = param = "on" || param = "On";
      }
  | _ ->
      output_string och (Format.sprintf "%s%s ???\n" cmd remain);
      conf

let encode_url s =
  let buf = Buffer.create (String.length s + 16) in
  String.iter
    (fun c ->
      match c with
      | 'A' .. 'Z'
      | 'a' .. 'z'
      | '0' .. '9'
      (* unreserved *)
      | '-' | '.' | '_' | '~'
      (* URL structure, kept as-is *)
      | ':' | '/' | '?' | '&' | '=' | ';' | '#' | '+' | '%' ->
          Buffer.add_char buf c
      | c -> Buffer.add_string buf (Printf.sprintf "%%%02X" (Char.code c)))
    s;
  Buffer.contents buf

let extract_quoted line =
  match String.index_opt line '"' with
  | None -> None
  | Some b -> (
      match String.index_from_opt line (b + 1) '"' with
      | None -> None
      | Some e when e > b + 1 -> Some (String.sub line (b + 1) (e - b - 1))
      | Some _ -> None (* "" empty url *))

(* number of GeneWeb pages which could not be fetched *)
let fetch_errors = ref 0

let one_http_call conf base och line =
  match extract_quoted line with
  | None ->
      Printf.eprintf "one_http_call: no quoted url in: %s\n%!"
        (Lutil.escape (Sutil.hide_url_passwd line))
  | Some url -> (
      let url = encode_url url in
      (* never print the wizard password, above all not in the book *)
      let shown_url = Sutil.hide_url_passwd url in
      let parts = String.split_on_char '?' url in
      if List.length parts > 1 then
        let evars =
          String.split_on_char '&' (Sutil.replace ';' '&' (List.nth parts 1))
        in
        let evars =
          List.map
            (fun kv ->
              let parts = String.split_on_char '=' kv in
              if List.length parts > 1 then (List.nth parts 0, List.nth parts 1)
              else (List.nth parts 0, ""))
            evars
        in
        if
          try List.assoc "m" evars = "D" && List.assoc "t" evars = "V"
          with Not_found -> false
        then output_string och "Command m=D;t=V is not available (yet)\\\\\n"
        else
          let _ = Unix.sleepf 0.05 in
          let resp = Ezcurl.get ~url () in
          match resp with
          | Ok { Ezcurl.code; body; _ } ->
              if bad_code code then (
                incr fetch_errors;
                Printf.eprintf "bad code when fetching %s: %d\n%!" shown_url
                  code;
                if not !gwtest then
                  output_string och
                    (Format.sprintf "Bad code when fetching %s: %d!\n"
                       (Lutil.escape shown_url) code))
              else if not (!dry_run || !gwtest) then (
                match Hutil.geneweb_alert body with
                | None -> process_html conf base och body
                | Some alert ->
                    incr fetch_errors;
                    let shown_line = Sutil.hide_url_passwd line in
                    Printf.eprintf "GeneWeb error: %s\n %s\n%!" alert
                      shown_line;
                    output_string och
                      (Format.sprintf "\\par\\textbf{GeneWeb}: %s\\par\n%s\n"
                         (Lutil.escape alert)
                         (Lutil.literal shown_line)))
              else ()
          | Error (_, msg) ->
              incr fetch_errors;
              Printf.eprintf "error when fetching %s\n %s\n%!" shown_url
                (Lutil.escape msg);
              output_string och
                (Format.sprintf "Error when fetching %s:\n %s\n"
                   (Lutil.escape shown_url) (Lutil.escape msg)))

(** print all images mentioned in the notes of a person *)
let print_images conf och images_list _key_str =
  (* \noindent so the first \parbox is not pushed right by \parindent, which
     was stealing enough width to drop the first row from three images to two. *)
  output_string och (Format.sprintf "\n\n\\noindent ");
  (* TODO manage Wide *)
  List.iter
    (fun (im_type, name, (ch, sec, ssec, _sssec), nbr) ->
      let width =
        Format.sprintf "%2.2f%s"
          (if Sutil.contains name "-wide" then conf.textwidth else conf.imgwidth)
          conf.unit
      in
      if Sutil.contains name "-wide" then Printf.eprintf "Wide image: %s\n" name;
      match im_type with
      | Imagek | Portrait | Vignette -> ()
      | Images | Wide ->
          (* FIXME may be unnecessary with \usepackage{grffile} *)
          let name1 = Sutil.replace_str "\\_{}" "_" name in
          let name = Filename.remove_extension name in
          let images_dir =
            String.concat Filename.dir_sep
              [ "."; "src"; conf.basename; "images" ]
          in
          let image_id =
            match lookup_image_id name1 with
            | Some id -> id
            | None ->
                (* normal case: who_is_where only lists photos with at
                   least two identified persons; id 0 = no person index *)
                if !verbose then (
                  Printf.eprintf
                    "Image (%s) sans index de personnes (%d noms connus)\n"
                    name1
                    (List.length !img_name_list);
                  let stem = Sutil.lower (Filename.remove_extension name1) in
                  List.iter
                    (fun (n, id) ->
                      if Sutil.contains (Sutil.lower n) stem then
                        Printf.eprintf "  proche : (%s) id=%d\n" n id)
                    !img_name_list);
                0
          in
          let anx_page, desc, fname, key_l, key_l_2, image_occ =
            match Hashtbl.find_opt !dict1 image_id with
            | Some (anx_page, desc, fname, key_l, key_l_2, image_occ) ->
                (anx_page, desc, fname, key_l, key_l_2, image_occ)
            | None ->
                if image_id <> 0 then
                  Printf.eprintf "Image_id (%d) (%s) non existant!\n" image_id
                    name1;
                (0, "dummy", "", [], [], [])
          in
          let img_number0 =
            match conf.imagelabels with
            | 1 -> Format.sprintf "%d.%d.%d" ch sec nbr
            | 3 -> Format.sprintf "%d.%d.%d" ch sec nbr
            | 4 -> Format.sprintf "%d.%d.%d.%d" ch sec ssec nbr
            | _ -> Format.sprintf "%d.%d.%d.%d" ch sec ssec nbr
          in
          (* never create/overwrite the sentinel entry 0: it would make the
             next unknown image silently reuse it *)
          if image_id <> 0 then
            Hashtbl.replace !dict1 image_id
              (anx_page, desc, fname, key_l, key_l_2, img_number0 :: image_occ);
          let img_number =
            match conf.imagelabels with
            | 1 -> Format.sprintf "\n\\hglabxsa{%d}{%d}{%d}" ch sec nbr
            | 3 -> Format.sprintf "\n\\hglabxa{%d}{%d}{%d}" ch sec nbr
            | 4 -> Format.sprintf "\n\\hglabxb{%d}{%d}{%d}{%d}" ch sec ssec nbr
            | _ -> Format.sprintf "\n\\hglabxa{%d}{%d}{%d}{%d}" ch sec ssec nbr
          in
          let img_label =
            if image_id <> 0 then
              Format.sprintf "\\label{img_ref_%d.%s}" image_id img_number0
            else ""
          in
          (* Record this photo for the <x PhotoCredits> table. Every image_id<>0
             photo has an img_ref label - and thus a resolvable page - so record
             them all, with an empty credit when none: the post-pass keeps the
             credited ones for the main list and, under <x ShowNoCredits on>,
             the credit-less ones for the separate list. *)
          if image_id <> 0 then (
            let credit =
              match Hashtbl.find_opt !dict_credits image_id with
              | Some c -> String.trim c
              | None -> ""
            in
            let aux_label =
              Format.sprintf "img_ref_%d.%s" image_id img_number0
            in
            (* name1 is the image file name (underscores restored); image_id is
                the who_is_where id. Both carried so the no-credit list can show
                the file and id to find the entry quickly. *)
            photocredits :=
              (aux_label, image_id, img_number0, name1, credit) :: !photocredits;
            (* per-page mode: this page's body photo *)
            page_images := ("photo", img_number0, credit) :: !page_images);
          (* list of persons present on this image *)
          (* TODO les personnes /z ont été éliminées!! *)
          let index_list =
            match Hashtbl.find_opt !dict1 image_id with
            | Some (anx_page, _desc, _fname, key_l, _key_l_2, _occ)
              when image_id <> 0 ->
                img_ok_list := image_id :: !img_ok_list;
                let index_l =
                  List.fold_left
                    (fun acc (key : MkImgDict.key) ->
                      let sn = Sutil.replace '_' ' ' key.pk_surname in
                      let sn = Sutil.particles sn in
                      let fn = Sutil.replace '_' ' ' key.pk_first_name in
                      if sn = "Dupontxxx" && fn = "Jeanxxx" then
                        Printf.eprintf "%s, %s, photo %s\n" sn fn
                          (if anx_page <> 0 then
                             Format.sprintf "%d/%d" image_id anx_page
                           else Format.sprintf "%s" img_number0);

                      Format.sprintf "\\index{%s, %s%s, photo %s}"
                        (Lutil.escape sn) (Lutil.escape fn)
                        (if key.pk_occ <> 0 then
                           Format.sprintf " (%d)" key.pk_occ
                         else "")
                        (if anx_page <> 0 then
                           Format.sprintf "%d/%d" image_id anx_page
                         else Format.sprintf "%s" img_number0)
                      :: acc)
                    [] key_l
                in
                String.concat "" index_l
            | _ -> ""
          in
          (* A "-wide" image takes the full text width, so it must own its
             row: emit an explicit \par BEFORE it (so it starts fresh, not
             tacked onto the end of a row of narrow images) and AFTER it (so
             the following image starts on a new row).  An explicit \par is
             more reliable here than trailing blank lines, which paragraph
             mode can swallow. *)
          let wide_sep =
            if Sutil.contains name "-wide" then "\\par\n" else ""
          in
          output_string och
            (Format.sprintf
               "%s\\parbox{%s}{\\includegraphics[width=%s]{%s%s%s}\\newline%s%s%s}%s\n"
               wide_sep width width images_dir Filename.dir_sep name img_number
               img_label index_list wide_sep))
    (List.rev images_list);
  output_string och (Format.sprintf "\n\n")

(* Per-page credits: emit a small footnotesize "Crédits" block for the images
   collected on the current page, then clear the accumulator. Credit-less
   photos are shown only under <x ShowNoCredits on>. A credit identical to the
   previous one on the line is written "idem" instead of being repeated. *)
let flush_page_credits och =
  let recs = List.rev !page_images in
  page_images := [];
  let recs =
    List.filter (fun (_k, _n, credit) -> credit <> "" || !show_no_credits) recs
  in
  (* Order the block by the ch.sec.nb number, not by render order: an image
     shown inline in the body is emitted before the end-of-page grid photos, so
     without this its (higher) number would appear out of place. A portrait has
     an empty number and sorts first. *)
  let num_key s =
    List.map
      (fun p -> try int_of_string p with _ -> -1)
      (String.split_on_char '.' s)
  in
  let recs =
    List.stable_sort
      (fun (_, a, _) (_, b, _) -> compare (num_key a) (num_key b))
      recs
  in
  if recs <> [] then
    let prev = ref "" in
    let items =
      List.map
        (fun (kind, number, credit) ->
          let word = if kind = "portrait" then "portrait" else "photo" in
          let num = if number = "" then "" else " " ^ number in
          let shown =
            if credit = "" then "sans crédit"
            else if credit = !prev then "idem"
            else Lutil.escape_text credit
          in
          if credit <> "" then prev := credit;
          Format.sprintf "%s%s (%s)" word num shown)
        recs
    in
    output_string och
      (Format.sprintf
         "\\par{\\footnotesize\\noindent Crédits photos~: %s.\\par}\n"
         (String.concat " ; " items))

let process_one_line conf base _dict1 _dict2 och line =
  if line <> "" then
    let line = Sutil.replace_str "%%%LIVRES%%%" !livres line in
    let line = Sutil.replace_str "%%%BASE%%%" conf.basename line in
    (* only the lines which query GeneWeb need the password: anything else
       ends up in the book *)
    let line =
      if Sutil.start_with "<a" 0 line || Sutil.start_with "<b" 0 line then
        Sutil.replace_str "%%%PASSWD%%%" conf.passwd line
      else line
    in

    let conf =
      match line.[0] with
      | '<' -> (
          match line.[1] with
          | 'a' | 'b' ->
              let content = get_a_content line in
              (* content is used both for database lookup (must stay raw)
                 and for writing into \index{}/\section{} (must be escaped) *)
              let content_tex = Lutil.escape content in
              let href = Hutil.get_href line in
              let href_attrl = Hutil.split_href href in
              let i = Hutil.get_href_attr "i" href_attrl in
              let p = Hutil.get_href_attr "p" href_attrl in
              let n = Hutil.get_href_attr "n" href_attrl in
              let oc = Hutil.get_href_attr "oc" href_attrl in
              (* get_real_person builds \index if any *)
              (try
                 let _fn, _sn, _ocn, _sp, _index_s =
                   Hutil.get_real_person base i p n oc content
                 in
                 ()
               with e ->
                 if conf.debug = 2 then
                   Printf.eprintf
                     "process_one_line: lookup failed for p=%s n=%s oc=%s (%s)\n\
                      %!"
                     p n oc (Printexc.to_string e));
              let key_str = Format.sprintf "%s.%s+%s" p oc n in
              let sec =
                (* -> chapter, 1-> section, ... *)
                match !current_level with
                | 0 -> ""
                | 1 ->
                    incr section;
                    mark_section och;
                    ""
                | 2 ->
                    incr subsection;
                    mark_section och;
                    "sub"
                | 3 ->
                    incr subsubsection;
                    mark_section och;
                    "subsub"
                | _ -> "subsubsub"
              in
              (* TODO review numbering and reset to 0 *)
              image_nbr :=
                if conf.imagelabels > !current_level + 1 then 0 else !image_nbr;
              image_nbr := if conf.imagelabels = 4 then 0 else !image_nbr;
              let index =
                if Sutil.contains line "\\index" then ""
                  (* index manually done *)
                else Format.sprintf "\\index{%s}" content_tex
                (* automatic index *)
              in
              if line.[1] = 'a' && not !gwtest then
                output_string och
                  (Format.sprintf "\\%ssection{%s%s}\n" sec content_tex index);

              (* Anything following </a> on the same line (e.g.
                 <em>(1859-1910)</em> 18 janvier 1901 ... <br />) used to be
                 silently discarded: this branch only ever used the anchor
                 text (section title) and the href (personal page fetch).
                 Render the tail through process_html so inline tags like
                 <em> and <br /> are resolved, right under the heading. *)
              (let tail =
                 let i = Sutil.contains_index line "</a>" in
                 if i = -1 then ""
                 else String.sub line (i + 4) (String.length line - i - 4)
               in
               if String.trim tail <> "" && not !gwtest then
                 process_html conf base och tail);

              (* Two-column body: open multicols AFTER the section title (and
                 its inline tail) so the heading stays full width, then run the
                 ancestry body, then close - balanced and local to this link.
                 Enabled per-link by <x Columns N> set before it. *)
              let cols_here =
                line.[1] = 'a' && !multicols_n > 1 && not !gwtest
              in
              if cols_here then
                output_string och
                  (Format.sprintf "\\begin{multicols}{%d}\n" !multicols_n);
              one_http_call conf base och line;
              if cols_here then output_string och "\n\\end{multicols}\n";

              if conf.collectimages && !images_in_page <> [] then
                print_images conf och !images_in_page key_str;
              images_in_page := [];
              (* per-page photo credits at the end of this personal page *)
              if !per_page_credits && not !gwtest then flush_page_credits och
              else page_images := [];
              if conf.hrule && not !gwtest then
                output_string och (Format.sprintf "\n\\vspace{0.5cm}\\hrule\n");
              conf
          | 'x' -> one_command conf base och line
          | 'y' ->
              do_y_line och line;
              conf
          | _ ->
              if not !gwtest then output_string och (line ^ "\n");
              conf)
      | _ ->
          if not !gwtest then output_string och (line ^ "\n");
          conf
    in
    conf
  else conf

(* Final safety net: rewrite the finished .tex replacing every &nbsp; (and the
   U+00A0 it decodes to, and an escaped \&nbsp; should any slip through) by a
   LaTeX unbreakable space "~".  process_tree_cumul already converts the
   entities it sees, but prose typed straight into family.txt (or an included
   .txt) is emitted verbatim by process_one_line and never passes through that
   walker - so those &nbsp; survive to the output.  A literal "&nbsp;" is never
   valid LaTeX, so this global pass is safe. *)
(* Replace EVERY occurrence of [sub] by [by] - a self-contained global
   replace, so we don't depend on whatever Sutil.replace_str does about
   repeated matches (a note line holds several &nbsp;). *)
let replace_all_sub sub by s =
  let ls = String.length s and lsub = String.length sub in
  if lsub = 0 then s
  else begin
    let buf = Buffer.create ls in
    let i = ref 0 in
    while !i <= ls - lsub do
      if String.sub s !i lsub = sub then (
        Buffer.add_string buf by;
        i := !i + lsub)
      else (
        Buffer.add_char buf s.[!i];
        incr i)
    done;
    Buffer.add_string buf (String.sub s !i (ls - !i));
    Buffer.contents buf
  end

let scrub_nbsp fname =
  if fname <> "" && Sys.file_exists fname then (
    let ic = open_in_bin fname in
    let s = really_input_string ic (in_channel_length ic) in
    close_in ic;
    let s = replace_all_sub "\\&nbsp;" "~" s in
    let s = replace_all_sub "&nbsp;" "~" s in
    let s = replace_all_sub "\xC2\xA0" "~" s in
    let oc = open_out_bin fname in
    output_string oc s;
    close_out oc)

(* Write the photo-credits side file next to the .tex output (family.pcredits).
   One record per line: aux_label<TAB>photo_number<TAB>credit. The
   mkPhotoCredits post-pass reads it, resolves aux_label -> page via the .aux,
   and builds the page-grouped list. Written even when empty (no credited
   photo) so the post-pass has a definite input and can blank the marker. *)
let write_photocredits fname_out records portraits show_nc =
  let fname = Filename.remove_extension fname_out ^ ".pcredits" in
  let oc = open_out fname in
  (* header directive read back by mkPhotoCredits. Each record:
       kind<TAB>aux_label<TAB>id<TAB>number<TAB>file<TAB>credit
     kind is "photo" or "portrait"; a portrait with no individual page has an
     empty aux_label and number (listed later without a page). *)
  Printf.fprintf oc "#shownocredits %d\n" (if show_nc then 1 else 0);
  List.iter
    (fun (aux_label, id, number, file, credit) ->
      Printf.fprintf oc "photo\t%s\t%d\t%s\t%s\t%s\n" aux_label id number file
        credit)
    records;
  Hashtbl.iter
    (fun id (number_opt, file, credit) ->
      let label, number =
        match number_opt with
        | Some n -> (Format.sprintf "img_ref_%d.%s" id n, n)
        | None -> ("", "")
      in
      Printf.fprintf oc "portrait\t%s\t%d\t%s\t%s\t%s\n" label id number file
        credit)
    portraits;
  close_out oc

(* Part 1: scaffold an absent who_is_where.txt from the body photos the run
   actually used. One skeleton entry per distinct filename, in first-seen
   order:  <id>;0;;<filename>;  (empty description and credit, no person
   \index lines) for the user to fill in. Only called when the file was
   absent, so it never clobbers user data. *)
(* Skeleton lines. A body photo's person(s) are unknown (left for the user);
   a portrait's subject is known so its description is pre-filled - but with NO
   \index line, since a portrait pictures a single person (itself). *)
let body_entry id name = Format.sprintf "%d;0;;%s;\n\n" id name

let portrait_entry id file fn sn =
  Format.sprintf "%d;0;%s %s;%s;\n\n" id (Sutil.replace '_' ' ' fn)
    (Sutil.replace '_' ' ' sn) file

(* Keep who_is_where.txt in step with the images the document actually uses.

   - absent: write a full skeleton (Part 1), ids from 1.
   - present: APPEND, in a marked block, only the images/portraits whose file
     is not registered yet (lookup_image_id = None), with ids continuing past
     the current maximum. Existing entries and the user's data are never
     touched. So a new person page or a new image added to a page simply shows
     up as fresh stub entries on the next build.

   Append is idempotent across runs: once appended, an entry is parsed on the
   next run, so lookup finds it and it is not added again. (A photo whose entry
   the user deliberately deleted while still using the image will reappear - a
   deliberate deletion should keep the entry with empty fields instead.) *)
let sync_who_is_where img_file used portraits existed =
  let dedup_first key lst =
    let seen = Hashtbl.create 100 in
    List.rev lst
    |> List.filter (fun x ->
        let k = key x in
        if Hashtbl.mem seen k then false
        else (
          Hashtbl.add seen k ();
          true))
  in
  let photos = dedup_first (fun n -> n) used in
  let ports = dedup_first (fun (f, _, _, _) -> f) portraits in
  if not existed then (
    if photos <> [] || ports <> [] then (
      let dir = Filename.dirname img_file in
      if not (Sys.file_exists dir) then
        ignore (Sys.command (Format.sprintf "mkdir -p %s" (Filename.quote dir)));
      let oc = open_out img_file in
      output_string oc
        "#\n\
         # who_is_where.txt - AUTO-GENERATED skeleton.\n\
         # One entry per image actually used, format:\n\
         #   image_id;annex_page;description;file.jpg;credit\n\
         # annex_page 0 = image in the body. Fill in description, credit and,\n\
         # below each body entry, one \\index{Surname, Firstname} line per\n\
         # identified person (see the manual). Then rebuild.\n\
         #\n\n";
      let id = ref 0 in
      if photos <> [] then output_string oc "# --- body photos ---\n\n";
      List.iter
        (fun name ->
          incr id;
          output_string oc (body_entry !id name))
        photos;
      if ports <> [] then output_string oc "# --- portraits ---\n\n";
      List.iter
        (fun (file, fn, sn, _ocn) ->
          incr id;
          output_string oc (portrait_entry !id file fn sn))
        ports;
      close_out oc;
      Printf.eprintf
        "who_is_where.txt was absent: wrote a skeleton to %s (%d body \
         photo(s), %d portrait(s)) - complete it and rebuild.\n"
        img_file (List.length photos) (List.length ports)))
  else
    (* incremental: only files not already registered *)
    let new_photos = List.filter (fun n -> lookup_image_id n = None) photos in
    let new_ports =
      List.filter (fun (f, _, _, _) -> lookup_image_id f = None) ports
    in
    if new_photos <> [] || new_ports <> [] then (
      let max_id = Hashtbl.fold (fun id _ m -> max id m) !dict1 0 in
      let oc = open_out_gen [ Open_append; Open_creat ] 0o644 img_file in
      Printf.fprintf oc "\n# --- added automatically: %d new image(s) ---\n\n"
        (List.length new_photos + List.length new_ports);
      let id = ref max_id in
      if new_photos <> [] then output_string oc "# --- body photos ---\n\n";
      List.iter
        (fun name ->
          incr id;
          output_string oc (body_entry !id name))
        new_photos;
      if new_ports <> [] then output_string oc "# --- portraits ---\n\n";
      List.iter
        (fun (file, fn, sn, _ocn) ->
          incr id;
          output_string oc (portrait_entry !id file fn sn))
        new_ports;
      close_out oc;
      Printf.eprintf
        "who_is_where.txt: appended %d new entr(y/ies) (%d body photo(s), %d \
         portrait(s)) - complete them and rebuild.\n"
        (List.length new_photos + List.length new_ports)
        (List.length new_photos) (List.length new_ports))

(* current version reads family.txt and runs pdflatex and makeindex *)
(* in a short future makeBook will handle the whole process including  *)
(* addition in each personnal page of image index information *)

let main () =
  Printexc.record_backtrace true;
  let usage =
    "Usage: " ^ Filename.basename Sys.argv.(0) ^ " [options] where options are:"
  in
  let speclist =
    [
      ("-bases", Arg.String (fun x -> bases := x), " Where are bases.");
      ("-base", Arg.String (fun x -> basename := x), " Choose base.");
      ("-gw", Arg.String (fun x -> gw_dir := x), " Set gw folder.");
      ("-passwd", Arg.String (fun x -> passwd := x), " Set wizard password.");
      ("-family", Arg.String (fun x -> family := x), " Choose family.");
      ("-famille", Arg.String (fun x -> family := x), " Choose family.");
      ( "-livres",
        Arg.String (fun x -> livres := x),
        " Where are the families files." );
      ( "-o",
        Arg.String (fun x -> out_file := x),
        " Name of the result (default family.gw2l)." );
      ( "-index",
        Arg.Int (fun x -> index := x),
        " Number of times makeindex is done." );
      ("-second", Arg.Set second, " Run Pdflatex a second time.");
      ("-dev", Arg.Set dev, " Run in the GitHub repo.");
      ("-dry_run", Arg.Set dry_run, " Don't process output.");
      ("-gwtest", Arg.Set gwtest, " GeneWeb test mode.");
      ("-debug", Arg.Int (fun x -> debug := x), " Debug traces level.");
      ("-treemode", Arg.Int (fun x -> treemode := x), " Print tree mode.");
      ( "-pass",
        Arg.Int (fun x -> passe := x),
        " Pass one or two (collect img references)." );
      ("-v", Arg.Set verbose, " Pdflatex mode (verbose or quiet).");
      ("-follow", Arg.Set follow, " Run Pdflatex.");
      ("-pdf", Arg.Set follow, " Run Pdflatex.");
      ( "-test",
        Arg.Int
          (fun x ->
            test_nb := x;
            test := true),
        " Choose test file." );
    ]
  in
  let speclist = List.sort compare speclist in
  let speclist = Arg.align speclist in
  let anonfun s = raise (Arg.Bad ("don't know what to do with " ^ s)) in
  Arg.parse speclist anonfun usage;

  let conf =
    make_conf !bases !basename !passwd !family !debug !verbose !treemode
  in

  let img_file =
    String.concat Filename.dir_sep
      [ !livres; !family ^ "-inputs"; "who_is_where.txt" ]
  in
  (* Part 1: remember whether who_is_where.txt existed at the start; if not, a
     skeleton is written from the used-photo collection at the end. *)
  who_existed := Sys.file_exists img_file;

  let fname_htm = Printf.sprintf "test/gwtolatex-test%d.html" !test_nb in
  let fname_txt = Filename.concat !livres (!family ^ ".txt") in
  let fname_out =
    if !test_nb <> 0 then Printf.sprintf "gwtolatex-test%d" !test_nb
    else !out_file
  in
  let mode, fname_in =
    if Sys.file_exists fname_txt then ("txt", fname_txt)
    else if Sys.file_exists fname_htm then ("html", fname_htm)
    else ("", fname_txt)
  in

  (* build images dictionnaries *)
  if !verbose then Printf.eprintf "Build images dicts\n";
  flush stderr;
  if not !gwtest then (
    let dict1_t, dict2_t, credits_t, img_name_l =
      MkImgDict.create_images_dicts img_file fname_txt
    in
    dict1 := dict1_t;
    dict2 := dict2_t;
    dict_credits := credits_t;
    img_name_list := img_name_l);
  if !basename = "" then (
    Arg.usage speclist usage;
    exit 2);
  let bname = !basename in
  (* TODO find a way to open base remotely *)
  try
    Driver.with_database (bname ^ ".gwb") @@ fun base ->
    let reorg =
      Sys.file_exists ((bname ^ ".gwb") // "config" // (bname ^ ".gwf"))
    in
    Printf.eprintf "Base %s is open, mode %s\n" bname
      (if reorg then "reorg" else "legacy");
    flush stderr;
    let och = if !gwtest then Stdlib.stderr else open_out fname_out in
    let ic = open_in_bin fname_in in
    if !debug = -1 then Sys.enable_runtime_warnings false;

    if !gwtest then
      Printf.eprintf
        "This is \027[32mmkTeX\027[0m version yyy %s running GW-test on base %s\n"
        Sutil.version conf.basename
    else
      Printf.eprintf
        "This is \027[32mmkTeX\027[0m version xxx %s for %s on base %s to %s \
         (%d)\n"
        Sutil.version conf.family conf.basename fname_out conf.debug;
    flush stderr;

    let tmp = ref conf in

    (match mode with
    | "html" ->
        (* for testing purposes *)
        let body = really_input_string ic (in_channel_length ic) in
        let _ = process_html conf base och body in
        close_in ic;
        close_out och;
        if not !gwtest then scrub_nbsp fname_out;
        exit 0
    | _ -> (
        tmp := conf;
        try
          while true do
            let line = input_line ic |> Sutil.strip_nl in
            flush stderr;
            tmp := process_one_line !tmp base dict1 dict2 och line
          done
        with End_of_file ->
          close_in ic;
          close_out och;
          if not !gwtest then scrub_nbsp fname_out));
    Printf.eprintf "\n";
    flush stderr;
    let out_channel = open_out_bin "dict1.dat" in
    Marshal.to_channel out_channel !dict1 [];
    close_out out_channel;
    img_ok_list := List.sort_uniq compare !img_ok_list;
    let out_channel = open_out_bin "list1.dat" in
    Marshal.to_channel out_channel !img_ok_list [];
    close_out out_channel;
    if not !gwtest then
      write_photocredits fname_out !photocredits portrait_recs !show_no_credits;
    if not !gwtest then
      sync_who_is_where img_file !used_images !used_portraits !who_existed;
    if !fetch_errors > 0 then (
      Printf.eprintf "mkTex: %d GeneWeb page(s) could not be fetched\n%!"
        !fetch_errors;
      exit Sutil.exit_incomplete)
  with e ->
    Printf.eprintf "Fatal error: %s\n%s%!" (Printexc.to_string e)
      (Printexc.get_backtrace ());
    exit 2

let () =
  try main ()
  with e ->
    Printf.eprintf "%s\n" (Printexc.to_string e);
    exit 1
