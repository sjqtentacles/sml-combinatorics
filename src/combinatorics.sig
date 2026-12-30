(* combinatorics.sig

   A small, pure combinatorial toolkit: exhaustive ENUMERATION of the standard
   combinatorial objects (permutations, k-combinations, integer partitions, and
   the reflected-binary Gray code) together with exact COUNTING functions over
   `IntInf.int` (binomial/falling-factorial coefficients, Catalan and Stirling
   numbers of the second kind, and the factorial).

   Everything is built on the Basis library only -- no FFI, no IO, no clock, no
   randomness, no threads -- so it is fully deterministic and behaves
   identically under MLton and Poly/ML. The counting functions return
   `IntInf.int`, so they never overflow regardless of the magnitude.

   Enumeration conventions:
     - `permutations xs` lists every permutation of `xs` in lexicographic order
       *with respect to the position of each element in the input list* (i.e.
       treating the input order as the underlying total order). For distinct
       input it yields `length xs`! results.
     - `nextPermutation cmp xs` is the classic in-place-style successor: the
       next permutation of `xs` in the lexicographic order induced by `cmp`,
       or `NONE` when `xs` is already the last (descending) arrangement.
     - `combinations k xs` lists every k-element sub-list of `xs`, preserving
       the input order within and between subsets (so the result is in
       lexicographic order of the chosen index sets).
     - `partitions n` lists the integer partitions of `n` (each a weakly
       descending `int list` summing to `n`); `partitions 0 = [[]]` and
       `partitions n = []` for `n < 0`. Parts are emitted with the largest
       part first.
     - `grayCode n` returns the `n`-bit reflected binary Gray code as the
       sequence of `2^n` integer code words, so consecutive entries (and the
       wrap-around pair) differ in exactly one bit. `grayCode 0 = [0]`.
       Raises `Domain` for n < 0 and `Size` for n > 30 (on every compiler,
       whatever the width of its `int`).

   Counting conventions (all exact, over `IntInf.int`):
     - `factorial n` = n!  for n >= 0  (raises `Domain` for n < 0).
     - `nCr n k` = C(n, k), the number of k-subsets of an n-set; 0 when k < 0
       or k > n. Satisfies the symmetry `nCr n k = nCr n (n-k)`.
     - `nPr n k` = n!/(n-k)!, the number of ordered k-arrangements; 0 when
       k < 0 or k > n.
     - `catalan n` = the n-th Catalan number C(2n,n)/(n+1) (raises `Domain`
       for n < 0).
     - `stirling2 n k` = S(n, k), the number of ways to partition an n-set into
       k non-empty unlabelled blocks; `stirling2 0 0 = 1`, and it is 0 when
       k < 0, k > n, or (n > 0 and k = 0). *)

signature COMBINATORICS =
sig
  (* ---- enumeration ---- *)

  (* All permutations of the input, in lexicographic order of element
     positions (input order treated as the underlying order). *)
  val permutations : 'a list -> 'a list list

  (* Next lexicographic permutation under `cmp`, or NONE if already last. *)
  val nextPermutation : ('a * 'a -> order) -> 'a list -> 'a list option

  (* All k-element sub-lists, in input order (lexicographic by index set). *)
  val combinations : int -> 'a list -> 'a list list

  (* Integer partitions of n (each weakly descending, largest part first). *)
  val partitions : int -> int list list

  (* n-bit reflected binary Gray code: 2^n integer code words, consecutive
     (and wrap-around) entries differing in exactly one bit. Raises Domain
     for n < 0 and Size for n > 30. *)
  val grayCode : int -> int list

  (* ---- counting (exact, over IntInf) ---- *)

  (* n!  (raises Domain for n < 0). *)
  val factorial : int -> IntInf.int

  (* C(n, k): k-subset count; 0 when k < 0 or k > n. *)
  val nCr : int -> int -> IntInf.int

  (* n!/(n-k)!: ordered k-arrangement count; 0 when k < 0 or k > n. *)
  val nPr : int -> int -> IntInf.int

  (* n-th Catalan number (raises Domain for n < 0). *)
  val catalan : int -> IntInf.int

  (* S(n, k): Stirling numbers of the second kind. *)
  val stirling2 : int -> int -> IntInf.int
end
