(* support.sml -- shared helpers for the sml-combinatorics tests.

   The library is entirely integer- and list-valued (no floating point), so
   comparisons are exact structural equality. These helpers add the few
   non-`int` flavours the harness does not ship with: `IntInf.int` scalars and
   nested `int list list` enumerations. They also collect the small reference
   tables (partition numbers, Bell numbers, factorials, Catalan numbers) and a
   couple of bit utilities used by the Gray-code checks.

   `IntInf.toString` is identical across MLton and Poly/ML, so failures print
   their values directly. *)

structure Support =
struct
  (* ---- IntInf scalar equality ---- *)
  fun checkBig name (expected : IntInf.int, actual : IntInf.int) =
    if expected = actual then Harness.check name true
    else ( Harness.check name false
         ; print ("       " ^ IntInf.toString expected ^ " <> "
                  ^ IntInf.toString actual ^ "\n") )

  (* ---- nested int-list equality (for enumeration outputs) ---- *)
  fun intListListToString xss =
    "[" ^ String.concatWith ","
      (List.map (fn xs => "[" ^ String.concatWith "," (List.map Int.toString xs) ^ "]") xss)
    ^ "]"

  fun checkIntListList name (expected : int list list, actual : int list list) =
    if expected = actual then Harness.check name true
    else ( Harness.check name false
         ; print ("       " ^ intListListToString expected ^ " <> "
                  ^ intListListToString actual ^ "\n") )

  (* ---- bit utilities for Gray-code checks ---- *)

  (* Population count of a non-negative int via Basis IntInf bit ops would be
     overkill; a plain shift loop is exact and compiler-agnostic. *)
  fun popcount n =
    let
      fun go (0, acc) = acc
        | go (m, acc) = go (m div 2, acc + (m mod 2))
    in
      if n < 0 then raise Domain else go (n, 0)
    end

  (* Hamming distance between two non-negative ints. *)
  fun hamming (a, b) = popcount (IntInf.toInt (IntInf.xorb (IntInf.fromInt a,
                                                            IntInf.fromInt b)))

  (* ---- reference tables (OEIS) ---- *)

  (* p(n): number of integer partitions, n = 0,1,2,...  (OEIS A000041). *)
  val partitionNumbers = [1, 1, 2, 3, 5, 7, 11, 15, 22, 30, 42]

  (* B(n): Bell numbers, sum_k S(n,k), n = 0,1,2,...  (OEIS A000110). *)
  val bellNumbers = [1, 1, 2, 5, 15, 52, 203, 877]

  (* Catalan numbers, n = 0,1,2,...  (OEIS A000108). *)
  val catalanNumbers = [1, 1, 2, 5, 14, 42, 132, 429, 1430]
end
