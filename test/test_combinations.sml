(* test_combinations.sml -- enumeration of k-combinations (k-subsets).

   Reference facts:
     - length (combinations k xs) = nCr (length xs) k.
     - combinations 2 [1,2,3,4] in index-lex order is
       [[1,2],[1,3],[1,4],[2,3],[2,4],[3,4]].
     - boundary: combinations 0 xs = [[]] (one empty subset);
       combinations k xs = [] when k < 0 or k > length xs;
       combinations (length xs) xs = [xs]. *)

structure CombinationTests =
struct
  open Support
  structure C = Combinatorics

  fun run () =
    let
      val () = Harness.section "combinations: counts match nCr"
      val () = checkBig "C(4,2) count = nCr 4 2"
                 (C.nCr 4 2,
                  IntInf.fromInt (List.length (C.combinations 2 [1,2,3,4])))
      val () = checkBig "C(5,3) count = nCr 5 3"
                 (C.nCr 5 3,
                  IntInf.fromInt (List.length (C.combinations 3 [1,2,3,4,5])))
      val () = checkBig "C(6,0) count = nCr 6 0"
                 (C.nCr 6 0,
                  IntInf.fromInt (List.length (C.combinations 0 [1,2,3,4,5,6])))
      val () = checkBig "C(6,6) count = nCr 6 6"
                 (C.nCr 6 6,
                  IntInf.fromInt (List.length (C.combinations 6 [1,2,3,4,5,6])))

      val () = Harness.section "combinations: lexicographic / input ordering"
      val () = checkIntListList "combinations 2 [1,2,3,4]"
                 ([[1,2],[1,3],[1,4],[2,3],[2,4],[3,4]],
                  C.combinations 2 [1,2,3,4])
      val () = checkIntListList "combinations 3 [1,2,3,4]"
                 ([[1,2,3],[1,2,4],[1,3,4],[2,3,4]],
                  C.combinations 3 [1,2,3,4])
      (* preserves input order even when not sorted. *)
      val () = checkIntListList "combinations 2 [4,1,3] keeps input order"
                 ([[4,1],[4,3],[1,3]], C.combinations 2 [4,1,3])

      val () = Harness.section "combinations: boundaries"
      val () = checkIntListList "combinations 0 xs = [[]]"
                 ([[]], C.combinations 0 [1,2,3])
      val () = checkIntListList "combinations (len) xs = [xs]"
                 ([[1,2,3]], C.combinations 3 [1,2,3])
      val () = checkIntListList "combinations k>len = []"
                 ([], C.combinations 4 [1,2,3])
      val () = checkIntListList "combinations negative k = []"
                 ([], C.combinations ~1 [1,2,3])
      val () = checkIntListList "combinations 1 enumerates singletons"
                 ([[1],[2],[3]], C.combinations 1 [1,2,3])
    in
      ()
    end
end
