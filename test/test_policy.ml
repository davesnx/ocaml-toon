let check_json msg expected actual =
  Alcotest.(check (testable Yojson.Safe.pp Yojson.Safe.equal))
    msg expected actual

let expect_ok msg f =
  match f () with
  | Ok v -> v
  | Error err -> Alcotest.failf "%s: %s" msg (Toon.error_to_string err)

let expect_error msg f =
  match f () with
  | Error err -> err
  | Ok v ->
      Alcotest.failf "%s: expected an error, got %s" msg
        (Yojson.Safe.pretty_to_string v)

module Intlit = struct
  let test () =
    [
      Testo.create "decode: id beyond native int is Intlit (strict)" (fun () ->
          let v =
            expect_ok "decode" (fun () ->
                Toon.decode "id: 18446744073709551615")
          in
          check_json "intlit"
            (`Assoc [ ("id", `Intlit "18446744073709551615") ])
            v);
      Testo.create "decode: id beyond native int is Intlit (non-strict)"
        (fun () ->
          let v =
            expect_ok "decode" (fun () ->
                Toon.decode ~strict:false "id: 18446744073709551615")
          in
          check_json "intlit"
            (`Assoc [ ("id", `Intlit "18446744073709551615") ])
            v);
      Testo.create "roundtrip: Intlit id" (fun () ->
          let json : Yojson.Safe.t =
            `Assoc [ ("id", `Intlit "18446744073709551615") ]
          in
          let v =
            expect_ok "decode" (fun () -> Toon.decode (Toon.encode json))
          in
          check_json "roundtrip" json v);
    ]
end

module Non_finite = struct
  let test () =
    [
      Testo.create "decode: 1e999 errors (strict)" (fun () ->
          ignore (expect_error "decode" (fun () -> Toon.decode "x: 1e999")));
      Testo.create "decode: 1e999 errors (non-strict)" (fun () ->
          ignore
            (expect_error "decode" (fun () ->
                 Toon.decode ~strict:false "x: 1e999")));
      Testo.create "decode: 1e308 is in range" (fun () ->
          ignore (expect_ok "decode" (fun () -> Toon.decode "x: 1e308")));
    ]
end

module Duplicate_keys = struct
  let test () =
    [
      Testo.create "encode: dedups duplicate object keys" (fun () ->
          let actual =
            Toon.encode (`Assoc [ ("a", `Int 1); ("a", `Int 2); ("b", `Int 3) ])
          in
          Alcotest.(check string) "deduped" "a: 2\nb: 3" actual);
      Testo.create "encode: dedup runs before tabular detection" (fun () ->
          let json : Yojson.Safe.t =
            `List
              [
                `Assoc [ ("a", `Int 1); ("a", `Int 2) ];
                `Assoc [ ("a", `Int 3) ];
              ]
          in
          let encoded = Toon.encode json in
          Alcotest.(check string) "encoded" "[2]{a}:\n  2\n  3" encoded;
          let decoded = expect_ok "decode" (fun () -> Toon.decode encoded) in
          check_json "roundtrip"
            (`List [ `Assoc [ ("a", `Int 2) ]; `Assoc [ ("a", `Int 3) ] ])
            decoded);
      Testo.create "decode: duplicate sibling key errors on its line (strict)"
        (fun () ->
          let err =
            expect_error "decode" (fun () -> Toon.decode "a: 1\nb: 2\na: 3")
          in
          Alcotest.(check int) "line" 3 err.line);
      Testo.create
        "decode: duplicate sibling key keeps first position, last value \
         (non-strict)" (fun () ->
          let v =
            expect_ok "decode" (fun () ->
                Toon.decode ~strict:false "a: 1\nb: 2\na: 3")
          in
          check_json "resolved" (`Assoc [ ("a", `Int 3); ("b", `Int 2) ]) v);
      Testo.create
        "decode: duplicate entry key in a keyed tabular list errors on its line"
        (fun () ->
          let err =
            expect_error "decode" (fun () ->
                Toon.decode "ids[2:]{n}:\n  a: 1\n  a: 2")
          in
          Alcotest.(check int) "line" 3 err.line);
      Testo.create
        "decode: duplicate field name in a tabular header errors on the header \
         line" (fun () ->
          let err =
            expect_error "decode" (fun () ->
                Toon.decode "items[1]{a,a}:\n  1,2")
          in
          Alcotest.(check int) "line" 1 err.line);
    ]
end

let test () = Intlit.test () @ Non_finite.test () @ Duplicate_keys.test ()
