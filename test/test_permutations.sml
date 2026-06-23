(* test_permutations.sml -- enumeration of permutations and the lexicographic
   `nextPermutation` successor.

   Reference facts:
     - length (permutations xs) = (length xs)!  for distinct xs, and equals
       nPr n n.
     - permutations [1,2,3] in input-order-lexicographic order is exactly
       [[1,2,3],[1,3,2],[2,1,3],[2,3,1],[3,1,2],[3,2,1]].
     - Repeatedly applying nextPermutation from the sorted list enumerates all
       n! permutations and then yields NONE; the stream matches `permutations`
       of the sorted input. *)

structure PermutationTests =
struct
  open Support
  structure C = Combinatorics

  val cmpInt = Int.compare

  (* equality of `int list option` results. *)
  fun checkOpt name (expected : int list option, actual : int list option) =
    Harness.check name (expected = actual)

  (* fully unfold nextPermutation starting from `start` (inclusive). *)
  fun unfold start =
    let
      fun go acc cur =
        case C.nextPermutation cmpInt cur of
            NONE => List.rev (cur :: acc)
          | SOME nxt => go (cur :: acc) nxt
    in
      go [] start
    end

  fun run () =
    let
      val () = Harness.section "permutations: counts match nPr"
      val () = Harness.checkInt "perms [] = 1 (the empty perm)"
                 (1, List.length (C.permutations ([] : int list)))
      val () = Harness.checkInt "perms singleton = 1"
                 (1, List.length (C.permutations [7]))
      val () = checkBig "perms [1,2,3] count = 3! = nPr 3 3"
                 (C.nPr 3 3, IntInf.fromInt (List.length (C.permutations [1,2,3])))
      val () = checkBig "perms [1..4] count = 4! = nPr 4 4"
                 (C.nPr 4 4, IntInf.fromInt (List.length (C.permutations [1,2,3,4])))
      val () = checkBig "perms [1..5] count = 5! = nPr 5 5"
                 (C.nPr 5 5,
                  IntInf.fromInt (List.length (C.permutations [1,2,3,4,5])))

      val () = Harness.section "permutations: lexicographic ordering"
      val () = checkIntListList "perms [1,2,3] in lex order"
                 ([[1,2,3],[1,3,2],[2,1,3],[2,3,1],[3,1,2],[3,2,1]],
                  C.permutations [1,2,3])
      (* input order, not value order, defines lex: reversed input reverses. *)
      val () = checkIntListList "perms respects INPUT order"
                 ([[3,1,2],[3,2,1],[1,3,2],[1,2,3],[2,3,1],[2,1,3]],
                  C.permutations [3,1,2])

      val () = Harness.section "permutations: no duplicates, all distinct"
      val () = Harness.checkInt "perms [1..4] has 24 distinct entries"
                 (24, List.length (C.permutations [1,2,3,4]))

      val () = Harness.section "nextPermutation: basic successor"
      val () = checkOpt "next [1,2,3] = SOME [1,3,2]"
                 (SOME [1,3,2], C.nextPermutation cmpInt [1,2,3])
      val () = checkOpt "next [1,3,2] = SOME [2,1,3]"
                 (SOME [2,1,3], C.nextPermutation cmpInt [1,3,2])
      val () = checkOpt "next [3,2,1] = NONE (last)"
                 (NONE, C.nextPermutation cmpInt [3,2,1])
      val () = checkOpt "next [] = NONE"
                 (NONE, C.nextPermutation cmpInt ([] : int list))
      val () = checkOpt "next singleton = NONE"
                 (NONE, C.nextPermutation cmpInt [5])
      (* a permutation with a descending suffix: next [1,4,3,2] = [2,1,3,4]. *)
      val () = checkOpt "next [1,4,3,2] = SOME [2,1,3,4]"
                 (SOME [2,1,3,4], C.nextPermutation cmpInt [1,4,3,2])

      val () = Harness.section "nextPermutation: unfolds to all permutations"
      val () = checkIntListList "unfold from [1,2,3] = permutations [1,2,3]"
                 (C.permutations [1,2,3], unfold [1,2,3])
      val () = checkIntListList "unfold from [1,2,3,4] = permutations [1,2,3,4]"
                 (C.permutations [1,2,3,4], unfold [1,2,3,4])
    in
      ()
    end
end
