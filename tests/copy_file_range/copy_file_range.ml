let with_file contents f =
  let path = Filename.temp_file "uring-copy" ".tmp" in
  let fd = Unix.openfile path [Unix.O_RDWR] 0 in
  Unix.unlink path;
  Fun.protect ~finally:(fun () -> Unix.close fd) @@ fun () ->
  let written = Unix.write_substring fd contents 0 (String.length contents) in
  assert (written = String.length contents);
  f fd

let () =
  let ring = Uring.create ~queue_depth:1 () in
  with_file "abcd" @@ fun src ->
  with_file "12345" @@ fun dst ->
  let copy a b len =
    Uring.copy_file_range ring ~src ~src_offset:(Optint.Int63.of_int a)
      ~dst ~dst_offset:(Optint.Int63.of_int b) ~len `Copy
  in
  List.iter (fun (a, b, len) ->
      match copy a b len with
      | exception Invalid_argument _ -> ()
      | _ -> assert false
    ) [-1, 0, 1; 0, -1, 1; 0, 0, -1];
  assert (Uring.active_ops ring = 0);
  let supported = Uring.op_supported (Uring.get_probe ring) Uring.Op.copy_file_range in
  let run a len =
    ignore (Option.get (copy a 1 len));
    assert (copy 0 0 1 = None);
    match Uring.wait ring with
    | Some { data = `Copy; result } -> Uring.Res.int_result result
    | None -> assert false
  in
  (* Truncating either the length or the EOF offset to 32 bits would give zero. *)
  let large = if Sys.word_size = 64 then 1 lsl 32 else max_int in
  let result = run 2 large in
  if supported then (
    assert (result = Ok 2);
    let eof = run large 1 in
    assert (eof = Ok 0);
    assert (Unix.lseek src 0 Unix.SEEK_CUR = 4);
    assert (Unix.lseek dst 0 Unix.SEEK_CUR = 5);
    ignore (Unix.lseek dst 0 Unix.SEEK_SET);
    let buf = Bytes.create 5 in
    let n = Unix.read dst buf 0 5 in
    assert (n = 5);
    assert (Bytes.to_string buf = "1cd45")
  ) else assert (result = Error Unix.EINVAL || result = Error Unix.EOPNOTSUPP);
  Uring.exit ring
