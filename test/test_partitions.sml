(* test_partitions.sml -- integer partitions of n.

   Reference facts:
     - The partition count p(n) follows OEIS A000041:
         p(0..10) = 1,1,2,3,5,7,11,15,22,30,42.
     - partitions 0 = [[]]  (the empty partition); partitions n = [] for n < 0.
     - Every emitted partition is weakly DESCENDING (largest part first) and
       sums to n.
     - partitions 4, largest-part-first, is
         [[4],[3,1],[2,2],[2,1,1],[1,1,1,1]]. *)

structure PartitionTests =
struct
  open Support
  structure C = Combinatorics

  fun isDescending [] = true
    | isDescending [_] = true
    | isDescending (a :: b :: rest) = a >= b andalso isDescending (b :: rest)

  fun sumsTo n xs = (List.foldl (op +) 0 xs) = n

  fun run () =
    let
      val () = Harness.section "partitions: counts match p(n) (A000041)"
      val () =
        List.app
          (fn (n, expected) =>
             Harness.checkInt
               ("p(" ^ Int.toString n ^ ") = " ^ Int.toString expected)
               (expected, List.length (C.partitions n)))
          (ListPair.zip (List.tabulate (length partitionNumbers, fn i => i),
                         partitionNumbers))

      val () = Harness.section "partitions: boundaries"
      val () = checkIntListList "partitions 0 = [[]]" ([[]], C.partitions 0)
      val () = checkIntListList "partitions ~3 = []" ([], C.partitions ~3)
      val () = checkIntListList "partitions 1 = [[1]]" ([[1]], C.partitions 1)
      val () = checkIntListList "partitions 2 = [[2],[1,1]]"
                 ([[2],[1,1]], C.partitions 2)
      val () = checkIntListList "partitions 4 (largest-part-first)"
                 ([[4],[3,1],[2,2],[2,1,1],[1,1,1,1]], C.partitions 4)

      val () = Harness.section "partitions: each is descending & sums to n"
      val () =
        List.app
          (fn n =>
             let val ps = C.partitions n
             in
               Harness.check
                 ("all partitions of " ^ Int.toString n ^ " are descending")
                 (List.all isDescending ps)
             ; Harness.check
                 ("all partitions of " ^ Int.toString n ^ " sum to " ^ Int.toString n)
                 (List.all (sumsTo n) ps)
             end)
          [1, 2, 3, 4, 5, 6, 7]
    in
      ()
    end
end
