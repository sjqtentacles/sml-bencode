(* test_encode.sml -- canonical encoding.

   Encoding is canonical, which for bencoding means exactly one rule with teeth:
   dictionary keys are emitted sorted ascending by raw byte order, regardless of
   the order the pairs were supplied in. Integers carry no leading zeros and no
   negative zero (those are produced by `IntInf.toString` for free, so the tests
   simply pin the spec strings). *)

structure EncodeTests =
struct
  open Support
  structure B = Bencode

  fun run () =
    let
      val () = Harness.section "encode integers"
      val () = Harness.checkString "encode 42" ("i42e", B.encode (B.BInt 42))
      val () = Harness.checkString "encode 0" ("i0e", B.encode (B.BInt 0))
      val () = Harness.checkString "encode ~42" ("i-42e", B.encode (B.BInt ~42))
      val () = Harness.checkString "encode 2^70"
                 ("i" ^ IntInf.toString (IntInf.pow (2, 70)) ^ "e",
                  B.encode (B.BInt (IntInf.pow (2, 70))))

      val () = Harness.section "encode byte strings"
      val () = Harness.checkString "encode spam"
                 ("4:spam", B.encode (B.BStr "spam"))
      val () = Harness.checkString "encode empty" ("0:", B.encode (B.BStr ""))

      val () = Harness.section "encode lists"
      val () = Harness.checkString "encode []" ("le", B.encode (B.BList []))
      val () = Harness.checkString "encode [spam,42]"
                 ("l4:spami42ee",
                  B.encode (B.BList [B.BStr "spam", B.BInt 42]))

      val () = Harness.section "encode dicts (canonical key order)"
      (* keys supplied in spec order stay put *)
      val () = Harness.checkString "encode sorted keys"
                 ("d3:bar4:spam3:fooi42ee",
                  B.encode (B.BDict [("bar", B.BStr "spam"),
                                     ("foo", B.BInt 42)]))
      (* keys supplied OUT of order are reordered to ascending byte order *)
      val () = Harness.checkString "encode reorders keys"
                 ("d3:bar4:spam3:fooi42ee",
                  B.encode (B.BDict [("foo", B.BInt 42),
                                     ("bar", B.BStr "spam")]))
      (* byte order, not length: "b" (0x62) sorts after "ab" (0x61 ...) *)
      val () = Harness.checkString "encode byte-order keys"
                 ("d1:ai1e2:abi2e1:bi3ee",
                  B.encode (B.BDict [("b", B.BInt 3),
                                     ("ab", B.BInt 2),
                                     ("a", B.BInt 1)]))
      val () = Harness.checkString "encode empty dict"
                 ("de", B.encode (B.BDict []))

      val () = Harness.section "encode rejects repeated dict keys"
      fun raisesEncode name v =
        Harness.check name ((ignore (B.encode v); false) handle B.Encode _ => true)
      val () = raisesEncode "adjacent repeats"
                 (B.BDict [("k", B.BInt 1), ("k", B.BInt 2), ("k", B.BInt 3)])
      val () = raisesEncode "repeats apart, equal values"
                 (B.BDict [("k", B.BInt 1), ("a", B.BInt 0), ("k", B.BInt 1)])
      val () = raisesEncode "nested dict"
                 (B.BList [B.BDict [("a", B.BDict [("", B.BInt 1), ("", B.BInt 2)])]])
      val () = Harness.checkString "same key at different depths is fine"
                 ("d1:kd1:ki1eee",
                  B.encode (B.BDict [("k", B.BDict [("k", B.BInt 1)])]))

      val () = Harness.section "toString escapes strings and keys"
      val () = Harness.checkString "plain text"
                 ("{\"a\": [\"x y~\", -1]}",
                  B.toString (B.BDict [("a", B.BList [B.BStr "x y~", B.BInt ~1])]))
      val () = Harness.checkString "quote"
                 ("[\"a\\\", \\\"b\"]", B.toString (B.BList [B.BStr "a\", \"b"]))
      val () = Harness.check "one string is not printed like two"
                 (B.toString (B.BList [B.BStr "a\", \"b"])
                  <> B.toString (B.BList [B.BStr "a", B.BStr "b"]))
      val () = Harness.checkString "backslash"
                 ("\"\\\\x00\"", B.toString (B.BStr "\\x00"))
      val () = Harness.checkString "bytes outside 0x20-0x7E"
                 ("\"\\x00\\x1f\\x7f\\xff\"", B.toString (B.BStr "\000\031\127\255"))
      val () = Harness.checkString "dict key"
                 ("{\"\\\"\\x0a\": 1}", B.toString (B.BDict [("\"\n", B.BInt 1)]))
    in
      ()
    end
end
