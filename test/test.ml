module Sexp = struct
  type t =
    | Atom of string
    | List of t list
end

module Csexp = Csexp.Make (Sexp)
open Csexp

let roundtrip x =
  let str = to_string x in
  match parse_string str with
  | Error (_, msg) -> failwith msg
  | Ok exp ->
    assert (exp = x);
    print_string str

let%expect_test _ =
  roundtrip (Sexp.Atom "foo");
  [%expect {|3:foo|}]

let%expect_test _ =
  roundtrip (Sexp.List []);
  [%expect {|()|}]

let%expect_test _ =
  roundtrip (Sexp.List [ Sexp.Atom "Hello"; Sexp.Atom "World!" ]);
  [%expect {|(5:Hello6:World!)|}]

let%expect_test _ =
  roundtrip
    (Sexp.List
       [ Sexp.List
           [ Sexp.Atom "metadata"
           ; Sexp.List [ Sexp.Atom "foo"; Sexp.Atom "bar" ]
           ]
       ; Sexp.List
           [ Sexp.Atom "produced-files"
           ; Sexp.List
               [ Sexp.List
                   [ Sexp.Atom "/tmp/coin"
                   ; Sexp.Atom
                       "/tmp/dune-memory/v2/files/b2/b295e63b0b8e8fae971d9c493be0d261.1"
                   ]
               ]
           ]
       ]);
  [%expect
    {|((8:metadata(3:foo3:bar))(14:produced-files((9:/tmp/coin63:/tmp/dune-memory/v2/files/b2/b295e63b0b8e8fae971d9c493be0d261.1))))|}]

let print_parsed r =
  match r with
  | Error msg -> Printf.printf "Error %S" msg
  | Ok sexp -> Printf.printf "Ok %S" (Csexp.to_string sexp)

let parse s =
  match parse_string s with
  | Ok x -> print_parsed (Ok x)
  | Error (_, msg) -> print_parsed (Error msg)

let%expect_test _ =
  parse "(3:foo)";
  [%expect {|
    Ok "(3:foo)" |}]

let%expect_test _ =
  parse "";
  [%expect {| Error "premature end of input" |}]

let%expect_test _ =
  parse "(";
  [%expect {| Error "premature end of input" |}]

let%expect_test _ =
  parse "(a)";
  [%expect {| Error "invalid character 'a', expected '(', ')' or '0'..'9'" |}]

let%expect_test _ =
  parse "(:)";
  [%expect {| Error "invalid character ':', expected '(', ')' or '0'..'9'" |}]

let%expect_test _ =
  parse "(4:foo)";
  [%expect {| Error "premature end of input" |}]

let%expect_test _ =
  parse "(5:foo)";
  [%expect {| Error "premature end of input" |}]

let%expect_test _ =
  parse "(3:foo)";
  [%expect {| Ok "(3:foo)" |}]

let sexp_then_stuff s =
  let fn, oc = Filename.open_temp_file "csexp-test" "" ~mode:[ Open_binary ] in
  let delete = lazy (Sys.remove fn) in
  at_exit (fun () -> Lazy.force delete);
  output_string oc s;
  close_out oc;
  let ic = open_in_bin fn in
  Csexp.input ic |> print_parsed;
  print_newline ();
  print_char (input_char ic);
  close_in ic;
  Lazy.force delete

let%expect_test _ =
  sexp_then_stuff "(3:foo)(3:foo)";
  [%expect {|
    Ok "(3:foo)"
    ( |}]

let%expect_test _ =
  sexp_then_stuff "(3:foo)Additional_stuff";
  [%expect {|
    Ok "(3:foo)"
    A |}]

let%expect_test _ =
  parse "(3:foo)(3:foo)";
  [%expect {| Error "data after canonical S-expression" |}]

let%expect_test _ =
  parse "(3:foo)additional_stuff";
  [%expect {| Error "data after canonical S-expression" |}]

let parse_many s =
  match parse_string_many s with
  | Error (_, msg) -> print_parsed (Error msg)
  | Ok xs -> xs |> List.iter (fun x -> print_parsed (Ok x))

let%expect_test "parse_string_many - parse empty string" =
  parse_many "";
  [%expect {| |}]

let%expect_test "parse_string_many - parse a single csexp" =
  parse_many "(3:foo)";
  [%expect {| Ok "(3:foo)" |}]

let%expect_test "parse_string_many - parse many csexp" =
  parse_many "(3:foo)(3:bar)";
  [%expect {| Ok "(3:foo)"Ok "(3:bar)" |}]

let%expect_test "serialised_length" =
  let csexp = Sexp.Atom "xxx" in
  print_endline (Csexp.to_string csexp);
  print_int (Csexp.serialised_length csexp);
  [%expect {|
    3:xxx
    5 |}];
  let csexp = Sexp.List [] in
  print_endline (Csexp.to_string csexp);
  print_int (Csexp.serialised_length csexp);
  [%expect {|
        ()
        2 |}];
  let csexp = Sexp.List [ Atom "xxx" ] in
  print_endline (Csexp.to_string csexp);
  print_int (Csexp.serialised_length csexp);
  [%expect {|
            (3:xxx)
            7 |}];
  let csexp = Sexp.List [ Atom "xxx"; Atom "xxx" ] in
  print_endline (Csexp.to_string csexp);
  print_int (Csexp.serialised_length csexp);
  [%expect {|
    (3:xxx3:xxx)
    12 |}]

let%expect_test "to_string, to_buffer, and to_channel agree across lengths" =
  let lengths = [ 0; 1; 9; 10; 11; 99; 100; 101; 999; 1000; 12345 ] in
  let make_atom len =
    Sexp.Atom
      (String.init len (fun i -> Char.chr (Char.code 'a' + (i mod 26))))
  in
  let check sexp =
    let s = Csexp.to_string sexp in
    assert (String.length s = Csexp.serialised_length sexp);
    (match Csexp.parse_string s with
    | Ok parsed -> assert (parsed = sexp)
    | Error (_, msg) -> failwith msg);
    let buf = Buffer.create 16 in
    Csexp.to_buffer buf sexp;
    assert (Buffer.contents buf = s);
    let fn, oc = Filename.open_temp_file "csexp-out" "" ~mode:[ Open_binary ] in
    match
      Csexp.to_channel oc sexp;
      close_out oc;
      let ic = open_in_bin fn in
      let from_chan = really_input_string ic (in_channel_length ic) in
      close_in ic;
      assert (from_chan = s)
    with
    | () -> Sys.remove fn
    | exception exn ->
      Sys.remove fn;
      raise exn
  in
  List.iter (fun len -> check (make_atom len)) lengths;
  check
    (Sexp.List
       [ Sexp.List []
       ; Sexp.List [ Sexp.Atom ""; make_atom 9; make_atom 10; make_atom 100 ]
       ; make_atom 1000
       ]);
  print_endline "ok";
  [%expect {| ok |}]

let%expect_test "to_string_many" =
  let roundtrip_many sexps =
    let str = Csexp.to_string_many sexps in
    assert (str = String.concat "" (List.map Csexp.to_string sexps));
    (match Csexp.parse_string_many str with
    | Ok parsed -> assert (parsed = sexps)
    | Error (_, msg) -> failwith msg);
    Printf.printf "%S\n" str
  in
  roundtrip_many [];
  roundtrip_many [ Sexp.Atom "foo" ];
  roundtrip_many
    [ Sexp.List [ Sexp.Atom "foo" ]; Sexp.List [ Sexp.Atom "bar" ] ];
  roundtrip_many
    [ Sexp.Atom ""
    ; Sexp.List []
    ; Sexp.List [ Sexp.Atom "Hello"; Sexp.Atom "World!" ]
    ; Sexp.Atom "0123456789"
    ];
  [%expect
    {|
    ""
    "3:foo"
    "(3:foo)(3:bar)"
    "0:()(5:Hello6:World!)10:0123456789"
    |}]
