(* demo.sml

   A tour of `sml-combinatorics` that prints a deterministic report: a few
   exhaustive enumerations (permutations, k-combinations, integer partitions,
   the reflected Gray code) alongside the exact `IntInf` counting functions and
   a small Pascal's triangle. Everything is pure and integer-valued, so the
   output is byte-identical under MLton and Poly/ML.

   Build and run with `make example`. *)

structure C = Combinatorics

fun line s = print (s ^ "\n")

(* render an int list like [1,2,3]. *)
fun ilst xs = "[" ^ String.concatWith "," (List.map Int.toString xs) ^ "]"
(* render a list of int lists like [[1],[2,3]]. *)
fun illst xss = "[" ^ String.concatWith ", " (List.map ilst xss) ^ "]"

val () = line "=== sml-combinatorics demo ===================================="
val () = line ""

(* ---- permutations ---- *)
val () = line "Permutations of [1,2,3]  (lexicographic by input order)"
val () = line ("  " ^ illst (C.permutations [1,2,3]))
val () = line ""

(* nextPermutation stream from the sorted list. *)
val () = line "nextPermutation walk from [1,2,3]"
val () =
  let
    fun walk cur =
      ( line ("  " ^ ilst cur)
      ; case C.nextPermutation Int.compare cur of
            NONE => ()
          | SOME nxt => walk nxt )
  in
    walk [1,2,3]
  end
val () = line ""

(* ---- combinations ---- *)
val () = line "Combinations: choose 2 of [1,2,3,4]"
val () = line ("  " ^ illst (C.combinations 2 [1,2,3,4]))
val () = line "Combinations: choose 3 of [1,2,3,4,5]"
val () = line ("  " ^ illst (C.combinations 3 [1,2,3,4,5]))
val () = line ""

(* ---- integer partitions ---- *)
val () = line "Integer partitions of 5  (largest part first)"
val () = line ("  " ^ illst (C.partitions 5))
val () = line ""

(* ---- Gray code ---- *)
val () = line "Reflected binary Gray code, 3 bits"
val () = line ("  " ^ ilst (C.grayCode 3))
val () = line ""

(* ---- counting functions (exact, IntInf) ---- *)
val () = line "Counting (exact over IntInf)"
val () = line ("  10!            = " ^ IntInf.toString (C.factorial 10))
val () = line ("  25!            = " ^ IntInf.toString (C.factorial 25))
val () = line ("  C(52,5)        = " ^ IntInf.toString (C.nCr 52 5))
val () = line ("  P(10,3)        = " ^ IntInf.toString (C.nPr 10 3))
val () = line ("  catalan 10     = " ^ IntInf.toString (C.catalan 10))
val () = line ("  S(10,3)        = " ^ IntInf.toString (C.stirling2 10 3))
val () = line ""

(* ---- Pascal's triangle via nCr ---- *)
val () = line "Pascal's triangle (rows 0..7, from nCr)"
val () =
  List.app
    (fn n =>
       let
         val row = List.tabulate (n + 1, fn k => IntInf.toString (C.nCr n k))
       in
         line ("  " ^ String.concatWith " " row)
       end)
    [0,1,2,3,4,5,6,7]
val () = line ""
val () = line "==============================================================="
