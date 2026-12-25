(* Copyright (c) 2024 H.Gouraud *)
open Gwtolatex

(* execution context *)
let dist_dir = ref "gw2l_dist"
let base = ref ""
let passwd = ref ""
let family = ref ""
let out_file = ref ""
let debug = ref 0
let mode = ref 0
let dev = ref false
let second = ref true
let index = ref 0
let verbose = ref false

(* Assumes we are running in bases folder because of GeneWeb security constraint *)
let livres = ref "../livres"
let bases = ref "."
let gw_dir = ref (try Sys.getenv "GW_BIN" with Not_found -> "")
let gw2l_dir = ref "gw2l_dist"
let test = ref false
let test_nb = ref 0

(*
Make a book for -family using data from -base with gw2l_options
Families info are stored in -livres
Bases are in -bases

The process is decomposed as follows
- run gw/gwu on base to create base.gw
- run gw2l/mkNewGw to create base-new.gw containing images reference data
- run gw/gwc on base-new.gw to create new temporary base

if the file family-inputs/who_is_where.txt does not exist, those three 
steps are not executed and the process continues whit base rather than base-new.

- run gw2l/mkTex on base-new and family to create family.tex file
- run pdflatex on family.tex
- run tweekIndex on family.ind to adjust/merge index entries
- run pdflatex again, until page numbers are stable, to obtain final version

(from the old Python solution)
Make-tweek-index-sorting.py $BASE $FAMILY
mv ./$FAMILY.idx ./$FAMILY-idx.sav
mv -f ./$FAMILY-out.idx ./$FAMILY.idx
makeindex $FAMILY
Make-tweek-index-merge.py $BASE $FAMILY NoPhotos
mv ./$FAMILY.ind ./$FAMILY-ind.sav
mv -f ./$FAMILY-out.ind ./$FAMILY.ind
pdflatex  $MODE $FAMILY

*)

let show_process_time start =
  let process_time = Unix.gettimeofday () -. start in
  Format.sprintf "%.3f" process_time

let main () =
  let usage =
    "Usage: "
    ^ Filename.basename Sys.argv.(0)
    ^ " [gw2l_options] where gw2l_options are:"
  in
  let speclist =
    [
      ("-bases", Arg.String (fun x -> bases := x), " Where are bases.");
      ("-base", Arg.String (fun x -> base := x), " Choose base.");
      ("-passwd", Arg.String (fun x -> passwd := x), " Set wizard password.");
      ("-gw", Arg.String (fun x -> gw_dir := x), " Set gw folder.");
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
      ("-once", Arg.Clear second, " Run Pdflatex only once.");
      ("-dev", Arg.Set dev, " Run in the GitHub repo.");
      ("-debug", Arg.Int (fun x -> debug := x), " Debug traces level.");
      ("-mode", Arg.Int (fun x -> mode := x), " Print tree mode.");
      ("-v", Arg.Set verbose, " verbose or quiet.");
      ( "-test",
        Arg.Int
          (fun x ->
            test_nb := x;
            test := true),
        " Choose test file." );
    ]
  in
  let start_time = Unix.gettimeofday () in
  let speclist = List.sort compare speclist in
  let speclist = Arg.align speclist in
  let anonfun s = raise (Arg.Bad ("don't know what to do with " ^ s)) in
  Arg.parse speclist anonfun usage;

  let ocmlrparam = if !verbose then "OCAMLRUNPARAM=b" else "" in
  let who_is_where_file =
    String.concat Filename.dir_sep
      [ !livres; !family ^ "-inputs"; "who_is_where.txt" ]
  in
  (* without who_is_where.txt, there is no image data to add to the base: the
     book is made from the base itself *)
  let who = Sys.file_exists who_is_where_file in
  let base_new = !base ^ "-new" in
  let work_base = if who then base_new else !base in
  Printf.eprintf
    "\nThis is \027[32mmkBook\027[0m version %s on base %s for family %s (%d)\n"
    Sutil.version !base !family !debug;
  flush stderr;

  let print_chan channel =
    let rec loop () =
      let () = print_endline (input_line channel) in
      loop ()
    in
    try loop () with End_of_file -> close_in channel
  in

  let _exec cmd =
    let ocaml_stdout, ocaml_stdin, ocaml_stderr =
      Unix.open_process_full cmd [||]
    in
    close_out ocaml_stdin;
    print_chan ocaml_stdout;
    print_chan ocaml_stderr
  in

  let _string_of_command () =
    let tmp_file = Filename.temp_file "" ".txt" in
    let _ = Sys.command @@ "minisat test.txt | grep 'SATIS' >" ^ tmp_file in
    let chan = open_in tmp_file in
    let s = input_line chan in
    close_in chan;
    s
  in

  (* install tex templates in bases/etc *)
  (* on excute dans le repo (dev) ou dans bases_dir *)
  if !verbose then Printf.eprintf "Installing TeX templates\n";

  (* etc/<base>/tex is the first place where gwd looks for templ=tex *)
  let etc_dir = String.concat Filename.dir_sep [ !bases; "etc"; work_base ] in
  let tex_dir = String.concat Filename.dir_sep [ !dist_dir; "tex" ] in
  let do_load_tex_files =
    Format.sprintf "mkdir -p %s && cp -R %s %s" etc_dir tex_dir etc_dir
  in
  let error = Sys.command do_load_tex_files in
  if error > 0 then (
    Printf.eprintf "Error while loading tex templates files (%d)\n" error;
    exit 1);
  flush stderr;

  if !verbose then Printf.eprintf "Bases dir is %s\n" !bases;

  if !verbose then Printf.eprintf "Create temp dir\n";
  (if not (Sys.file_exists "tmp") then
     try
       let _ = Sys.command (Format.sprintf "mkdir tmp") in
       ()
     with Sys_error _ -> Printf.eprintf "Failed to create tmp dir\n");
  flush stderr;

  (* collect options *)
  let gw2l_options = [] in
  let gw2l_options =
    if !livres <> "" then Format.sprintf "-livres %s" !livres :: gw2l_options
    else gw2l_options
  in
  let gw2l_options =
    if !family <> "" then Format.sprintf "-family %s" !family :: gw2l_options
    else gw2l_options
  in
  let gw2l_options =
    if !gw_dir <> "" then Format.sprintf "-gw %s" !gw_dir :: gw2l_options
    else gw2l_options
  in
  let gw2l_options =
    if !passwd <> "" then Format.sprintf "-passwd %s" !passwd :: gw2l_options
    else gw2l_options
  in
  let gw2l_options =
    if !debug <> 0 then Format.sprintf "-debug %d" !debug :: gw2l_options
    else gw2l_options
  in
  let gw2l_options =
    if !mode <> 0 then Format.sprintf "-mode %d" !mode :: gw2l_options
    else gw2l_options
  in
  let gw2l_options = if !verbose then "-v" :: gw2l_options else gw2l_options in
  let gw2l_options_for base =
    String.concat " " (Format.sprintf "-base %s" base :: gw2l_options)
  in

  if who then (
    (* Create base.gw file *)
    if !verbose then Printf.eprintf "Create %s.gw file\n" !base;
    let gwu = Filename.concat !gw_dir "gwu" in
    let out = Filename.concat !bases !base ^ ".gw" in
    let make_gw_file =
      Format.sprintf "%s %s -bd %s -o %s %s" ocmlrparam gwu !bases out !base
    in
    if !verbose then Printf.eprintf "Commd: %s\n" make_gw_file;
    flush stderr;
    let error = Sys.command make_gw_file in
    if error > 0 then (
      Printf.eprintf "Error while creating .gw file (%d)\n" error;
      exit 1);
    flush stderr;

    (* make new .gw file *)
    if !verbose then Printf.eprintf "Make new %s-new.gw file\n" !base;
    let make_new_gw = Filename.concat !dist_dir "mkNewGw" in
    let make_new_gw_file =
      Format.sprintf "%s %s %s\n" ocmlrparam make_new_gw
        (gw2l_options_for !base)
    in
    if !verbose then Printf.eprintf "Commd: %s\n" make_new_gw_file;
    flush stderr;
    let error = Sys.command make_new_gw_file in
    if error > 0 then (
      Printf.eprintf "Error while creating new gw file (%d)\n\n" error;
      exit 1);
    flush stderr;

    (* make new base from base-new.gw *)
    if !verbose then Printf.eprintf "Make new base: %s-new.gw\n" !base;
    flush stderr;
    let gwc = Filename.concat !gw_dir "gwc" in
    let in_file = String.concat Filename.dir_sep [ !bases; base_new ^ ".gw" ] in
    let log_file = String.concat Filename.dir_sep [ "tmp"; "gwc.log" ] in
    let make_new_base =
      Format.sprintf "%s %s -bd %s -f -nowarn -o %s %s > %s" ocmlrparam gwc
        !bases base_new in_file log_file
    in
    if !verbose then Printf.eprintf "Commd: %s\n" make_new_base;
    flush stderr;
    let error = Sys.command make_new_base in
    if error > 0 then (
      Printf.eprintf
        {|Error while creating new base (%d)
Inspect %s/tmp/gwc.log for possible errors.|}
        error !bases;
      exit 1);
    flush stderr);

  (* run mkTex *)
  (* output and aux files are in ./tmp *)
  if !verbose then Printf.eprintf "Run MkTeX\n";
  flush stderr;
  let mkTex_exe = Filename.concat !gw2l_dir "mkTex" in
  let gw2l_options = gw2l_options_for work_base in
  let out_file = String.concat Filename.dir_sep [ "tmp"; !family ^ ".tex" ] in
  let make_tex_file =
    Format.sprintf "%s %s -o %s %s" ocmlrparam mkTex_exe out_file gw2l_options
  in
  if !verbose then Printf.eprintf "Commd: %s\n" make_tex_file;
  flush stderr;
  let error = Sys.command make_tex_file in
  (* some GeneWeb pages are missing: go on, but say so at the end *)
  let incomplete = error = Sutil.exit_incomplete in
  if error > 0 && not incomplete then (
    Printf.eprintf "Error while creating .tex file (%d)\n" error;
    exit 1);
  flush stderr;

  (* run mkUpdImgl *)
  (* output and aux files are in ./tmp *)
  if !verbose then Printf.eprintf "Run MkUpdImgl\n";
  flush stderr;
  let mkUpdImgl_exe = Filename.concat !gw2l_dir "mkUpdImgl" in
  let upd_tex_file = Format.sprintf "%s  %s" mkUpdImgl_exe gw2l_options in
  if !verbose then Printf.eprintf "Commd: %s\n" upd_tex_file;
  flush stderr;
  let error = Sys.command upd_tex_file in
  if error > 0 then (
    Printf.eprintf "Error while updating .tex file (%d)\n" error;
    exit 1);
  flush stderr;
  let out_file = String.concat Filename.dir_sep [ "tmp"; !family ^ ".tmp" ] in
  let out_file2 = String.concat Filename.dir_sep [ "tmp"; !family ^ ".tex" ] in
  (try Sys.rename out_file out_file2
   with Sys_error e ->
     let _ = Printf.eprintf "Error while renaming .tmp file (%s)\n" e in
     exit 1);

  (* cleanup pass (remove empty \begin{hgitemize} .. \end{hgitemize}) *)
  (*
  let clean_tex_file =
    Printf.sprintf
      {|perl -i.bak -0777 -pe 's/\begin{hgitemize}\n\n\end{hgitemize}//g' %s|}
      (Filename.concat "tmp" (!family ^ ".tex"))
  in
  let error = Sys.command clean_tex_file in
  if error > 0 then (
    Printf.eprintf "Error while cleaning .tex file (%d)\n\n" error;
    exit 1);
  *)

  (* run pdflatex *)
  Printf.eprintf "Running \027[32mpdfLaTeX\027[0m for %s\n" !family;
  let aux_file = String.concat Filename.dir_sep [ "tmp"; !family ^ ".aux" ] in
  let do_rm_aux = Printf.sprintf "rm %s" aux_file in
  let _ = Sys.command do_rm_aux in
  let mode = if !verbose then "" else "-interaction=batchmode" in
  let make_pdf_file =
    Printf.sprintf "pdflatex -output-directory=%s %s %s" "tmp" mode
      (!family ^ ".tex")
  in
  if !verbose then Printf.eprintf "Commd: %s\n" make_pdf_file;
  flush stderr;
  let error = Sys.command make_pdf_file in
  if error > 0 then (
    Printf.eprintf "Error while creating .pdf file (%d)\n\n" error;
    exit 1);
  flush stderr;

  (* run makeindex and mkTweekInd. Must be done again each time the .idx file
     changes *)
  let make_index_file () =
    Printf.eprintf "Running \027[32mmakeIndex\027[0m for %s\n" !family;
    let idx_file = String.concat Filename.dir_sep [ "tmp"; !family ^ ".idx" ] in
    (* makeindex does not like absolute paths! *)
    let make_index = Printf.sprintf "makeindex %s" idx_file in
    if !verbose then Printf.eprintf "Commd: %s\n" make_index;
    flush stderr;
    let error = Sys.command make_index in
    if error > 0 then (
      Printf.eprintf "Error while creating index file (%d)\n\n" error;
      exit 1);
    flush stderr;

    (* run mkTweekInd *)
    if !verbose then Printf.eprintf "Run mkTweekInd\n";
    let tweek_index_exe = Filename.concat !gw2l_dir "mkTweekInd" in
    (* makeindex does not like absolute paths! *)
    let tweek_index =
      Printf.sprintf "%s %s -family %s" ocmlrparam tweek_index_exe !family
    in
    if !verbose then Printf.eprintf "Commd: %s\n" tweek_index;
    flush stderr;
    let error = Sys.command tweek_index in
    if error > 0 then (
      Printf.eprintf "Error while managing index file (%d)\n\n" error;
      exit 1);
    flush stderr
  in
  make_index_file ();

  (* run mkPhotoCredits: the first pdflatex has produced tmp/family.aux with
     the real page of every photo, so the <x PhotoCredits> table can now be
     built and injected into the .tex, in place of its marker. Must run before
     the second pdflatex, which typesets it. Harmless when the document has no
     <x PhotoCredits> (the pass finds no marker and does nothing). *)
  if !verbose then Printf.eprintf "Run mkPhotoCredits\n";
  let photo_credits_exe = Filename.concat !gw2l_dir "mkPhotoCredits" in
  let photo_credits =
    Printf.sprintf "%s %s -family %s%s" ocmlrparam photo_credits_exe !family
      (if !verbose then " -v" else "")
  in
  if !verbose then Printf.eprintf "Commd: %s\n" photo_credits;
  flush stderr;
  let error = Sys.command photo_credits in
  if error > 0 then (
    Printf.eprintf "Error while building photo credits (%d)\n\n" error;
    exit 1);
  flush stderr;

  (* run pdflatex again until the table of contents, the references and the
     index are stable. Two runs are not enough when the table of contents gets
     longer than what the first run left for it. *)
  let digests exts =
    List.map
      (fun ext ->
        let f = String.concat Filename.dir_sep [ "tmp"; !family ^ ext ] in
        if Sys.file_exists f then Digest.file f else "")
      exts
  in
  let max_runs = 6 in
  let rec rerun n =
    let refs = digests [ ".aux"; ".toc" ] in
    let idx = digests [ ".idx" ] in
    Printf.eprintf "Running \027[32mpdfLaTeX\027[0m again (run %d) for %s\n" n
      !family;
    flush stderr;
    let error = Sys.command make_pdf_file in
    if error > 0 then (
      Printf.eprintf "Error during pdflatex run %d (%d)\n\n" n error;
      exit 1);
    let index_changed = digests [ ".idx" ] <> idx in
    if index_changed then make_index_file ();
    if index_changed || digests [ ".aux"; ".toc" ] <> refs then
      if n < max_runs then rerun (n + 1)
      else
        Printf.eprintf
          "Warning: page numbers are still changing after %d pdflatex runs\n" n
  in
  if !second then rerun 2;
  flush stderr;

  (* insert annexe *)
  let annex_file =
    String.concat Filename.dir_sep
      [ !livres; !family ^ "-inputs"; "Annexes.pdf" ]
  in
  if Sys.file_exists annex_file then (
    Printf.eprintf "\027[32mAppend annex\027[0m\n";
    let annex_cmd =
      Format.sprintf "%s %s %s"
        (Filename.concat !gw2l_dir "append-annex.sh")
        !family !livres
    in
    flush stderr;
    let error = Sys.command annex_cmd in
    if error > 0 then
      Printf.eprintf "Error while appending annex (%d)\n\n" error;
    flush stderr);

  (* move pdf to livres *)
  Printf.eprintf "\027[32mMove\027[0m .pdf file to Livres\n";
  let pdf_file = String.concat Filename.dir_sep [ "tmp"; !family ^ ".pdf" ] in
  let final_pdf_file =
    String.concat Filename.dir_sep [ !livres; !family ^ ".pdf" ]
  in
  let do_mv_pdf = Printf.sprintf "mv %s %s" pdf_file final_pdf_file in
  let error = Sys.command do_mv_pdf in
  if error > 0 then (
    Printf.eprintf "Error while moving pdf file(%d)\n\n" error;
    exit 1);
  flush stderr;

  Printf.eprintf "\027[32mResult\027[0m file is in %s\n" final_pdf_file;
  Printf.eprintf "\027[32mProcess time\027[0m is %s s\n"
    (show_process_time start_time);
  if incomplete then (
    Printf.eprintf
      "\027[31mWarning\027[0m: the book is INCOMPLETE, some GeneWeb pages \
       could not be fetched (is gwd running?)\n";
    exit Sutil.exit_incomplete);
  flush stderr

let () =
  try main ()
  with e ->
    Printf.eprintf "%s\n" (Printexc.to_string e);
    exit 1
