(* test_graycode.sml -- the n-bit reflected binary Gray code.

   Reference facts:
     - length (grayCode n) = 2^n.
     - grayCode 0 = [0]; grayCode 1 = [0,1]; grayCode 2 = [0,1,3,2];
       grayCode 3 = [0,1,3,2,6,7,5,4].
     - Consecutive entries differ in EXACTLY one bit, and so do the
       wrap-around last/first pair (it is a Gray cycle).
     - The standard closed form is g(i) = i xor (i div 2); the sequence is a
       permutation of 0..2^n-1. *)

structure GrayCodeTests =
struct
  open Support
  structure C = Combinatorics

  fun pow2 n = IntInf.toInt (IntInf.pow (2, n))

  (* consecutive Hamming distances (including wrap-around) all equal 1. *)
  fun allAdjacentDifferByOneBit xs =
    let
      val v = Vector.fromList xs
      val n = Vector.length v
      fun ok i =
        if i >= n then true
        else
          let
            val a = Vector.sub (v, i)
            val b = Vector.sub (v, (i + 1) mod n)
          in
            hamming (a, b) = 1 andalso ok (i + 1)
          end
    in
      n = 0 orelse ok 0
    end

  (* the sequence is a permutation of 0 .. 2^n - 1. *)
  fun isPermutationOfRange n xs =
    let
      fun insert (x, []) = [x]
        | insert (x, y :: ys) = if x <= y then x :: y :: ys else y :: insert (x, ys)
      val sorted = List.foldl insert [] xs
    in sorted = List.tabulate (pow2 n, fn i => i) end

  fun run () =
    let
      val () = Harness.section "grayCode: length is 2^n"
      val () =
        List.app
          (fn n =>
             Harness.checkInt
               ("length (grayCode " ^ Int.toString n ^ ") = 2^" ^ Int.toString n)
               (pow2 n, List.length (C.grayCode n)))
          [0, 1, 2, 3, 4, 5, 6]

      val () = Harness.section "grayCode: known small sequences"
      val () = Harness.checkIntList "grayCode 0 = [0]" ([0], C.grayCode 0)
      val () = Harness.checkIntList "grayCode 1 = [0,1]" ([0,1], C.grayCode 1)
      val () = Harness.checkIntList "grayCode 2 = [0,1,3,2]" ([0,1,3,2], C.grayCode 2)
      val () = Harness.checkIntList "grayCode 3 = [0,1,3,2,6,7,5,4]"
                 ([0,1,3,2,6,7,5,4], C.grayCode 3)

      val () = Harness.section "grayCode: consecutive entries differ by 1 bit"
      val () =
        List.app
          (fn n =>
             Harness.check
               ("grayCode " ^ Int.toString n ^ " adjacency (incl. wrap)")
               (allAdjacentDifferByOneBit (C.grayCode n)))
          [1, 2, 3, 4, 5, 6]

      val () = Harness.section "grayCode: is a permutation of 0..2^n-1"
      val () =
        List.app
          (fn n =>
             Harness.check
               ("grayCode " ^ Int.toString n ^ " covers 0..2^n-1")
               (isPermutationOfRange n (C.grayCode n)))
          [0, 1, 2, 3, 4, 5]

      val () = Harness.section "grayCode: argument range"
      fun outcome n =
        (ignore (C.grayCode n); "returned")
        handle Domain => "Domain" | Size => "Size" | _ => "other exception"
      val () = Harness.checkString "grayCode ~1 raises Domain" ("Domain", outcome ~1)
      val () = Harness.checkString "grayCode 31 raises Size" ("Size", outcome 31)
      val () = Harness.checkString "grayCode 62 raises Size" ("Size", outcome 62)
      val () = Harness.checkString "grayCode 1000 raises Size" ("Size", outcome 1000)
    in
      ()
    end
end
