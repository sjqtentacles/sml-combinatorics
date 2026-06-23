(* test_counting.sml -- exact IntInf counting functions.

   Reference facts:
     - factorial: 0!=1, 5!=120, 10!=3628800, 20!=2432902008176640000,
       25! = 15511210043330985984000000 (overflows 63-bit Int; IntInf is exact).
     - nCr symmetry: nCr n k = nCr n (n-k); Pascal's rule
       nCr n k = nCr (n-1) (k-1) + nCr (n-1) k; row sums to 2^n.
       Known: C(5,2)=10, C(10,5)=252, C(52,5)=2598960.
     - nPr n k = n!/(n-k)!: P(5,2)=20, P(10,3)=720, and nPr n n = factorial n.
     - catalan: 1,1,2,5,14,42,132,429,1430 (A000108), and the closed forms
       catalan n = nCr (2n) n / (n+1) = nCr (2n) n - nCr (2n) (n+1).
     - stirling2: S(0,0)=1, S(n,0)=0 (n>0), S(n,n)=1, S(n,1)=1,
       S(4,2)=7, S(5,3)=25, and the Bell numbers B(n)=sum_k S(n,k). *)

structure CountingTests =
struct
  open Support
  structure C = Combinatorics

  fun big n = IntInf.fromInt n

  fun run () =
    let
      val () = Harness.section "factorial"
      val () = checkBig "0! = 1" (big 1, C.factorial 0)
      val () = checkBig "1! = 1" (big 1, C.factorial 1)
      val () = checkBig "5! = 120" (big 120, C.factorial 5)
      val () = checkBig "10! = 3628800" (big 3628800, C.factorial 10)
      val () = checkBig "20! = 2432902008176640000"
                 (valOf (IntInf.fromString "2432902008176640000"), C.factorial 20)
      val () = checkBig "25! exact (beyond 63-bit)"
                 (valOf (IntInf.fromString "15511210043330985984000000"),
                  C.factorial 25)
      val () = Harness.checkRaises "factorial ~1 raises Domain"
                 (fn () => C.factorial ~1)

      val () = Harness.section "nCr: known values"
      val () = checkBig "C(5,2) = 10" (big 10, C.nCr 5 2)
      val () = checkBig "C(10,5) = 252" (big 252, C.nCr 10 5)
      val () = checkBig "C(52,5) = 2598960" (big 2598960, C.nCr 52 5)
      val () = checkBig "C(0,0) = 1" (big 1, C.nCr 0 0)
      val () = checkBig "C(n,0) = 1" (big 1, C.nCr 9 0)
      val () = checkBig "C(n,n) = 1" (big 1, C.nCr 9 9)
      val () = checkBig "C(5,6) = 0 (k>n)" (big 0, C.nCr 5 6)
      val () = checkBig "C(5,~1) = 0 (k<0)" (big 0, C.nCr 5 ~1)

      val () = Harness.section "nCr: symmetry nCr n k = nCr n (n-k)"
      val () =
        List.app
          (fn (n, k) =>
             checkBig
               ("C(" ^ Int.toString n ^ "," ^ Int.toString k ^ ") = C("
                ^ Int.toString n ^ "," ^ Int.toString (n - k) ^ ")")
               (C.nCr n k, C.nCr n (n - k)))
          [(5,2), (10,3), (12,5), (20,7), (30,11)]

      val () = Harness.section "nCr: Pascal's rule & row sums"
      val () =
        List.app
          (fn (n, k) =>
             checkBig
               ("Pascal C(" ^ Int.toString n ^ "," ^ Int.toString k ^ ")")
               (C.nCr n k, IntInf.+ (C.nCr (n-1) (k-1), C.nCr (n-1) k)))
          [(5,2), (8,3), (10,4)]
      val () =
        List.app
          (fn n =>
             let
               val rowSum =
                 List.foldl IntInf.+ (big 0)
                   (List.tabulate (n + 1, fn k => C.nCr n k))
             in
               checkBig
                 ("sum_k C(" ^ Int.toString n ^ ",k) = 2^" ^ Int.toString n)
                 (IntInf.pow (2, n), rowSum)
             end)
          [0, 1, 5, 10]

      val () = Harness.section "nPr: known values"
      val () = checkBig "P(5,2) = 20" (big 20, C.nPr 5 2)
      val () = checkBig "P(10,3) = 720" (big 720, C.nPr 10 3)
      val () = checkBig "P(n,0) = 1" (big 1, C.nPr 7 0)
      val () = checkBig "P(n,n) = n!" (C.factorial 6, C.nPr 6 6)
      val () = checkBig "P(5,6) = 0 (k>n)" (big 0, C.nPr 5 6)
      val () = checkBig "P(5,~1) = 0 (k<0)" (big 0, C.nPr 5 ~1)
      (* nPr n k = nCr n k * k! *)
      val () =
        List.app
          (fn (n, k) =>
             checkBig
               ("P(" ^ Int.toString n ^ "," ^ Int.toString k ^ ") = C*k!")
               (C.nPr n k, IntInf.* (C.nCr n k, C.factorial k)))
          [(5,2), (8,3), (10,4)]

      val () = Harness.section "catalan: A000108 & closed forms"
      val () =
        List.app
          (fn (n, expected) =>
             checkBig
               ("catalan " ^ Int.toString n ^ " = " ^ Int.toString expected)
               (big expected, C.catalan n))
          (ListPair.zip (List.tabulate (length catalanNumbers, fn i => i),
                         catalanNumbers))
      val () =
        List.app
          (fn n =>
             checkBig
               ("catalan " ^ Int.toString n ^ " = C(2n,n)/(n+1)")
               (C.catalan n,
                IntInf.div (C.nCr (2 * n) n, big (n + 1))))
          [0, 1, 2, 3, 5, 8]
      val () = Harness.checkRaises "catalan ~1 raises Domain"
                 (fn () => C.catalan ~1)

      val () = Harness.section "stirling2: known values & boundaries"
      val () = checkBig "S(0,0) = 1" (big 1, C.stirling2 0 0)
      val () = checkBig "S(n,0) = 0 (n>0)" (big 0, C.stirling2 4 0)
      val () = checkBig "S(n,n) = 1" (big 1, C.stirling2 6 6)
      val () = checkBig "S(n,1) = 1" (big 1, C.stirling2 6 1)
      val () = checkBig "S(4,2) = 7" (big 7, C.stirling2 4 2)
      val () = checkBig "S(5,3) = 25" (big 25, C.stirling2 5 3)
      val () = checkBig "S(5,6) = 0 (k>n)" (big 0, C.stirling2 5 6)
      val () = checkBig "S(5,~1) = 0 (k<0)" (big 0, C.stirling2 5 ~1)

      val () = Harness.section "stirling2: Bell numbers B(n) = sum_k S(n,k)"
      val () =
        List.app
          (fn (n, expected) =>
             let
               val bell =
                 List.foldl IntInf.+ (big 0)
                   (List.tabulate (n + 1, fn k => C.stirling2 n k))
             in
               checkBig ("B(" ^ Int.toString n ^ ") = " ^ Int.toString expected)
                 (big expected, bell)
             end)
          (ListPair.zip (List.tabulate (length bellNumbers, fn i => i),
                         bellNumbers))
    in
      ()
    end
end
