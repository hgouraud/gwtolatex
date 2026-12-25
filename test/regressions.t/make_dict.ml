(* dict1.dat and list1.dat, as written by mkTex, with one image *)
let write name v =
  let oc = open_out_bin name in
  Marshal.to_channel oc v [];
  close_out oc

let () =
  let dict1 = Hashtbl.create 1 in
  Hashtbl.add dict1 7 (0, "R&D, 50% d'image_1", "f.jpg", [], [], [ "4.1.2" ]);
  write "dict1.dat" dict1;
  write "list1.dat" [ 7 ]
