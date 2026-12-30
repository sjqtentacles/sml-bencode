(* test_malformed.sml -- every malformed input must be rejected.

   `decode` parses exactly one bencoded value spanning the WHOLE input. Anything
   else -- trailing bytes, leading zeros, negative zero, bad lengths,
   unterminated containers, empty input -- raises `Bencode.Decode`. These tests
   only care THAT an exception is raised (via `Harness.checkRaises`), matching
   the documented contract in `bencode.sig`. *)

structure MalformedTests =
struct
  open Support
  structure B = Bencode

  fun rejects name s = Harness.checkRaises name (fn () => B.decode s)

  fun run () =
    let
      val () = Harness.section "reject empty / junk"
      val () = rejects "empty input" ""
      val () = rejects "bare letter" "x"
      val () = rejects "trailing bytes after value" "i42eXYZ"
      val () = rejects "trailing bytes after string" "4:spamextra"

      val () = Harness.section "reject malformed integers"
      val () = rejects "leading zero i03e" "i03e"
      val () = rejects "leading zeros i007e" "i007e"
      val () = rejects "negative zero i-0e" "i-0e"
      val () = rejects "negative leading zero i-03e" "i-03e"
      val () = rejects "empty integer ie" "ie"
      val () = rejects "lone minus i-e" "i-e"
      val () = rejects "unterminated integer i42" "i42"
      val () = rejects "non-digit integer i4x2e" "i4x2e"

      val () = Harness.section "reject malformed byte strings"
      val () = rejects "length exceeds input 5:spam" "5:spam"
      val () = rejects "missing colon 4spam" "4spam"
      val () = rejects "negative length -1:" "-1:x"
      val () = rejects "leading-zero length 04:spam" "04:spam"
      val () = rejects "bare length 4" "4"
      val () = rejects "length but no body 3:" "3:"

      val () = Harness.section "reject unterminated containers"
      val () = rejects "unterminated list l4:spam" "l4:spam"
      val () = rejects "unterminated empty list l" "l"
      val () = rejects "unterminated dict d3:foo3:bar" "d3:foo3:bar"
      val () = rejects "unterminated empty dict d" "d"

      val () = Harness.section "reject malformed dicts"
      (* a dict key must be a byte string, not an integer *)
      val () = rejects "dict key not a string di1ei2ee" "di1ei2ee"
      (* odd number of dict elements: key with no value *)
      val () = rejects "dict missing value d3:fooe" "d3:fooe"

      val () = Harness.section "reject unsorted or repeated dict keys"
      fun message name (expected, s) =
        Harness.checkString name
          (expected, (ignore (B.decode s); "accepted") handle B.Decode m => m)
      val unsorted = "dict keys not sorted"
      val duplicate = "duplicate dict key"
      val () = message "unsorted keys b, a" (unsorted, "d1:bi1e1:ai2ee")
      val () = message "repeated key a" (duplicate, "d1:ai1e1:ai2ee")
      val () = message "longer key before its prefix" (unsorted, "d2:aai1e1:ai2ee")
      val () = message "empty key not first" (unsorted, "d1:ai1e0:i2ee")
      val () = message "last of three keys out of order"
                 (unsorted, "d1:ai1e1:ci2e1:bi3ee")
      val () = message "unsorted keys in a nested dict"
                 (unsorted, "ld1:bi1e1:ai2eee")
      val () = message "bytes compare unsigned: 0xFF before 0x7F"
                 (unsorted, "d1:\255i1e1:\127i2ee")
      val () = message "ascending keys accepted"
                 ("accepted", "d0:i0e1:ai1e2:aai2e1:bi3e1:\255i4ee")
      val () = message "a nested dict starts its own order"
                 ("accepted", "d1:bd1:ai1eee")

      val () = Harness.section "decodeLenient: unsorted keys only"
      fun lenient name (expected, s) =
        Harness.check name
          (B.decodeLenient s = expected handle B.Decode _ => false)
      fun lenientRejects name (expected, s) =
        Harness.checkString name
          (expected, (ignore (B.decodeLenient s); "accepted") handle B.Decode m => m)
      val ba = B.BDict [("b", B.BInt 1), ("a", B.BInt 2)]
      val () = lenient "unsorted keys keep their order" (ba, "d1:bi1e1:ai2ee")
      val () = lenient "unsorted keys in nested dicts"
                 (B.BDict [("z", B.BList [ba]), ("c", ba)],
                  "d1:zld1:bi1e1:ai2eee1:cd1:bi1e1:ai2eee")
      val () = lenient "sorted keys" (B.decode "d1:ai1e1:bi2ee", "d1:ai1e1:bi2ee")
      val () = lenient "empty dict" (B.BDict [], "de")
      val () = Harness.checkString "encode sorts the result"
                 ("d1:ai2e1:bi1ee",
                  B.encode (B.decodeLenient "d1:bi1e1:ai2ee") handle B.Decode m => m)
      val () = lenientRejects "adjacent repeat" (duplicate, "d1:ai1e1:ai2ee")
      val () = lenientRejects "repeat apart" (duplicate, "d1:bi1e1:ai2e1:bi1ee")
      val () = lenientRejects "repeat in a nested dict"
                 (duplicate, "d1:bd1:xi1e1:ai1e1:xi2ee1:ai1ee")
      val () = lenientRejects "same key at different depths"
                 ("accepted", "d1:bd1:bi1eee")
      val () = lenientRejects "leading zero" ("leading zero", "d1:bi03e1:ai2ee")
      val () = lenientRejects "trailing bytes"
                 ("trailing bytes after value", "d1:bi1e1:ai2eex")
      val () = lenientRejects "unterminated" ("unterminated dict", "d1:bi1e1:ai2e")
      val () = lenientRejects "key without value" ("dict key without value", "d1:bi1e1:ae")
      val () = lenientRejects "key not a string"
                 ("dict key must be a byte string", "d1:bi1ei1ei2ee")

      val () = Harness.section "over-long lengths fail the same way on every int width"
      val past = "byte string runs past end of input"
      val () = message "length 2^31-1" (past, "2147483647:")
      val () = message "length 2^31" (past, "2147483648:")
      val () = message "length 2^63" (past, "9223372036854775808:")
      val () = message "length one past the body" (past, "4:abc")
      val () = message "length equal to the body" ("accepted", "3:abc")
    in
      ()
    end
end
