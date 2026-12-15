module L = Codegen.Layout

let check ?width name expected layout =
  Alcotest.(check string) name expected (L.render ?width layout)

let test_lines () =
  check "lines end in newlines" "a\nb\n" (L.concat [ L.line "a"; L.line "b" ]);
  check "empty renders nothing" "" L.empty;
  check "linef formats" "x = 1\n" (L.linef "%s = %d" "x" 1)

let test_indent () =
  check "nested blocks indent" "fn f() {\n    if x {\n        y\n    }\n}\n"
    (L.concat
       [
         L.line "fn f() {";
         L.indent (L.concat [ L.line "if x {"; L.indent (L.line "y"); L.line "}" ]);
         L.line "}";
       ]);
  check "blank lines carry no indentation" "    a\n\n    b\n"
    (L.indent (L.concat [ L.line "a"; L.blank; L.line "b" ]));
  check "custom indent width" "  a\n" (L.indent ~by:2 (L.line "a"))

let test_text () =
  check "trailing newline adds no line" "    a\n    b\n" (L.indent (L.text "a\nb\n"));
  check "no trailing newline" "a\nb\n" (L.text "a\nb");
  check "inner blank lines kept" "a\n\nb\n" (L.text "a\n\nb\n")

let test_when () =
  check "when true" "a\n" (L.when_ true (fun () -> L.line "a"));
  check "when false" "" (L.when_ false (fun () -> failwith "not forced"))

let test_fit () =
  let broken = L.concat [ L.line "long("; L.indent (L.line "x"); L.line ")" ] in
  check "fits" "short(x)\n" (L.fit ~flat:"short(x)" broken);
  check "too wide breaks" "long(\n    x\n)\n" ~width:5 (L.fit ~flat:"long(x)" broken);
  check "indentation counts against the width" "    long(\n        x\n    )\n" ~width:10
    (L.indent (L.fit ~flat:"long(x)" broken));
  check "exactly the width fits" "abcde\n" ~width:5 (L.fit ~flat:"abcde" broken);
  check "only the measured columns count" "ab{cde}\n" ~width:5
    (L.fit ~measure:5 ~flat:"ab{cde}" broken);
  check "a measure that is too wide breaks" "long(\n    x\n)\n" ~width:5
    (L.fit ~measure:6 ~flat:"ab{cde}" broken)

let test_wrap () =
  let parens = L.wrap ~prefix:"(" ~suffix:")" in
  check "one line" "(a)\n" (parens (L.line "a"));
  check "later lines hang under the prefix" "(match x with\n | A -> 1\n | B -> 2)\n"
    (parens (L.concat [ L.line "match x with"; L.line "| A -> 1"; L.line "| B -> 2" ]));
  check "inside an indentation" "    try\n      (a\n       b)\n    with E -> c\n"
    (L.indent
       (L.concat
          [
            L.line "try";
            L.indent ~by:2 (parens (L.concat [ L.line "a"; L.line "b" ]));
            L.line "with E -> c";
          ]));
  check "nested indentation inside the block is kept" "(f\n   x)\n"
    (parens (L.concat [ L.line "f"; L.indent ~by:2 (L.line "x") ]));
  check "blank lines stay blank" "(a\n\n b)\n"
    (parens (L.concat [ L.line "a"; L.blank; L.line "b" ]));
  check "multi-character prefix and suffix" "begin a\n      b end\n"
    (L.wrap ~prefix:"begin " ~suffix:" end" (L.concat [ L.line "a"; L.line "b" ]));
  check "empty block renders nothing" "" (parens L.empty);
  check "a blank first line keeps the prefix" "  (\n   a)\n"
    (L.indent ~by:2 (parens (L.concat [ L.blank; L.line "a" ])));
  let fitted flat = parens (L.fit ~flat (L.concat [ L.line "z"; L.line "z" ])) in
  check "a fit is measured after the prefix" "(abcd)\n" ~width:5 (fitted "abcd");
  check "a fit that no longer fits breaks" "(z\n z)\n" ~width:5 (fitted "abcde")

let () =
  Alcotest.run "layout"
    [
      ( "layout",
        [
          Alcotest.test_case "lines" `Quick test_lines;
          Alcotest.test_case "indent" `Quick test_indent;
          Alcotest.test_case "text" `Quick test_text;
          Alcotest.test_case "when_" `Quick test_when;
          Alcotest.test_case "fit" `Quick test_fit;
          Alcotest.test_case "wrap" `Quick test_wrap;
        ] );
    ]
