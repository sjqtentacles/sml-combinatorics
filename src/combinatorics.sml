(* combinatorics.sml

   Implementation of `COMBINATORICS`: pure, Basis-only enumeration and exact
   `IntInf` counting. No FFI, IO, clock, randomness, or threads -- the structure
   is sealed opaquely (`:> COMBINATORICS`) so only the signature leaks. *)

structure Combinatorics :> COMBINATORICS =
struct

  (* ---------------------------------------------------------------- *)
  (*  enumeration                                                     *)
  (* ---------------------------------------------------------------- *)

  (* All permutations, in lexicographic order of element POSITIONS: we pick
     each element of the input in turn (preserving input order) as the head,
     recurse on the remaining elements, and so the first element varies slowest.
     For distinct input of length n this yields n! lists. *)
  fun permutations xs =
    let
      (* every (front-reversed prefix, element, suffix) split of a list, so the
         picked elements come out in input order. *)
      fun picks (_, []) = []
        | picks (front, y :: ys) =
            (y, List.revAppend (front, ys)) :: picks (y :: front, ys)
    in
      case xs of
          [] => [[]]
        | _ =>
            List.concat
              (List.map
                 (fn (y, rest) => List.map (fn p => y :: p) (permutations rest))
                 (picks ([], xs)))
    end

  (* Next lexicographic permutation under `cmp` (classic algorithm):
       1. find the largest i with a[i] < a[i+1] (the pivot);
       2. find the largest j > i with a[j] > a[i];
       3. swap a[i], a[j];
       4. reverse the suffix after i.
     Returns NONE when the sequence is already non-increasing (the last one). *)
  fun nextPermutation cmp xs =
    let
      val v = Array.fromList xs
      val n = Array.length v
      fun lt (a, b) = cmp (a, b) = LESS
      fun gt (a, b) = cmp (a, b) = GREATER

      (* largest i in [0, n-2] with v[i] < v[i+1], or ~1 if none. *)
      fun findPivot i =
        if i < 0 then ~1
        else if lt (Array.sub (v, i), Array.sub (v, i + 1)) then i
        else findPivot (i - 1)

      val pivot = findPivot (n - 2)
    in
      if pivot < 0 then NONE
      else
        let
          (* largest j > pivot with v[j] > v[pivot]. *)
          fun findSucc j =
            if gt (Array.sub (v, j), Array.sub (v, pivot)) then j
            else findSucc (j - 1)
          val j = findSucc (n - 1)
          val tmp = Array.sub (v, pivot)
          val () = Array.update (v, pivot, Array.sub (v, j))
          val () = Array.update (v, j, tmp)
          (* reverse the suffix v[pivot+1 ..]. *)
          fun rev (lo, hi) =
            if lo >= hi then ()
            else
              let val t = Array.sub (v, lo)
              in Array.update (v, lo, Array.sub (v, hi))
               ; Array.update (v, hi, t)
               ; rev (lo + 1, hi - 1)
              end
          val () = rev (pivot + 1, n - 1)
        in
          SOME (Array.foldr (op ::) [] v)
        end
    end

  (* All k-element sub-lists in input order. For each head we either take it
     (and choose k-1 from the tail) or skip it (and choose k from the tail);
     taking first keeps the lexicographic-by-index ordering. *)
  fun combinations k xs =
    if k < 0 then []
    else if k = 0 then [[]]
    else
      case xs of
          [] => []
        | y :: ys =>
            List.map (fn c => y :: c) (combinations (k - 1) ys)
            @ combinations k ys

  (* Integer partitions of n, largest part first. We enumerate partitions whose
     largest part is at most `maxPart`, descending in the first (largest) part,
     so the overall order is [n], then partitions led by the next smaller
     head, ... down to all-ones. *)
  fun partitions n =
    if n < 0 then []
    else if n = 0 then [[]]
    else
      let
        (* partitions of `m` using parts <= `cap`, each weakly descending. *)
        fun go (m, cap) =
          if m = 0 then [[]]
          else
            let
              val hi = Int.min (m, cap)
              fun forHead p =
                if p < 1 then []
                else List.map (fn rest => p :: rest) (go (m - p, p))
                     @ forHead (p - 1)
            in
              forHead hi
            end
      in
        go (n, n)
      end

  (* n-bit reflected binary Gray code via the closed form g(i) = i xor (i>>1),
     for i = 0 .. 2^n - 1. n is capped at 30, the largest n for which 2^n fits
     a 32-bit `int`, so both compilers accept the same arguments. *)
  fun grayCode n =
    if n < 0 then raise Domain
    else if n > 30 then raise Size
    else
      let
        val count = IntInf.toInt (IntInf.pow (2, n))
        fun gray i =
          let val ii = IntInf.fromInt i
          in IntInf.toInt (IntInf.xorb (ii, IntInf.~>> (ii, 0w1))) end
      in
        List.tabulate (count, gray)
      end

  (* ---------------------------------------------------------------- *)
  (*  counting (exact, IntInf)                                        *)
  (* ---------------------------------------------------------------- *)

  fun factorial n =
    if n < 0 then raise Domain
    else
      let
        fun go (i, acc) =
          if i > n then acc
          else go (i + 1, IntInf.* (acc, IntInf.fromInt i))
      in
        go (1, 1)
      end

  (* C(n, k) by the multiplicative formula on the smaller of k, n-k, so the
     running product stays as small as possible; exact throughout. *)
  fun nCr n k =
    if k < 0 orelse k > n orelse n < 0 then 0
    else
      let
        val k = Int.min (k, n - k)
        fun go (i, acc) =
          if i > k then acc
          else
            (* acc * (n - k + i) / i  is integral at every step. *)
            go (i + 1,
                IntInf.div (IntInf.* (acc, IntInf.fromInt (n - k + i)),
                            IntInf.fromInt i))
      in
        go (1, 1)
      end

  (* P(n, k) = n * (n-1) * ... * (n-k+1). *)
  fun nPr n k =
    if k < 0 orelse k > n orelse n < 0 then 0
    else
      let
        fun go (i, acc) =
          if i >= k then acc
          else go (i + 1, IntInf.* (acc, IntInf.fromInt (n - i)))
      in
        go (0, 1)
      end

  (* n-th Catalan number = C(2n, n) - C(2n, n+1) (always non-negative, exact). *)
  fun catalan n =
    if n < 0 then raise Domain
    else IntInf.- (nCr (2 * n) n, nCr (2 * n) (n + 1))

  (* S(n, k), Stirling numbers of the second kind, via the recurrence
       S(n,k) = k*S(n-1,k) + S(n-1,k-1),
     with S(0,0)=1 and the usual boundary zeros. Computed bottom-up over a
     single row to keep it allocation-light and exact. *)
  fun stirling2 n k =
    if k < 0 orelse k > n orelse n < 0 then 0
    else if n = 0 then 1            (* here k = 0 too *)
    else if k = 0 then 0
    else
      let
        (* row r holds [S(r,0), S(r,1), ..., S(r,r)]. *)
        fun step row =
          let
            val arr = Vector.fromList row
            val r = Vector.length arr   (* = previous n; new length r+1 *)
            fun entry j =
              let
                val left  = if j - 1 >= 0 andalso j - 1 < r
                            then Vector.sub (arr, j - 1) else 0
                val above = if j < r then Vector.sub (arr, j) else 0
              in
                IntInf.+ (IntInf.* (IntInf.fromInt j, above), left)
              end
          in
            List.tabulate (r + 1, entry)
          end
        fun build (cur, level) =
          if level = n then cur else build (step cur, level + 1)
        val finalRow = build ([1], 0)   (* row for n = 0 is [S(0,0)] = [1] *)
      in
        List.nth (finalRow, k)
      end

end
