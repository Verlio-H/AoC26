structure Day3 =
struct
  open Common 

  fun check arr (x, y) = if String.sub (Array.sub (arr, y), x) = #"#" then 1 else 0

  fun run_common [] _ = ERROR "Empty input"
    | run_common input scan_func =
    let
      val strip_lf = String.translate (fn #"\n" => "" | #"\r" => "" | c => str c)
      val arr = Array.fromList (List.map strip_lf input)
      val width = String.size (strip_lf (Array.sub (arr, 0)))
      val height = Array.length arr
      val check = check arr
      val scan = scan_func width height check
      val int_arr = Array2.tabulate Array2.RowMajor (height, width, scan 1 0)
    in
      OK (Array2.fold Array2.RowMajor (op +) 0 int_arr)
    end

  fun run1 input =
    let
      fun scan_func width height check n acc (x, y) =
        if n + y >= height orelse n + x >= width then acc
        else
          let 
            val scan = scan_func width height check
            val c0 = check (x, y)
            val new_acc = acc + check (n + x, y) * check (x, n + y) * check (n + x, n + y)
          in
            if c0 = 0 then acc
            else scan (n + 1) new_acc (x, y)
          end
    in
      run_common input scan_func
    end

  fun run2 input =
    let
      fun scan_func width height check n acc (x, y) =
        if n + y >= height orelse n + x >= width then acc
        else
          let 
            val scan = scan_func width height check
            val c_tl = check (x, y)
            fun helper m acc =
              let
                val tr = (x + n, y - m)
                val bl = (x + m, y + n)
                val br = (x + n + m, y + n - m)
              in
                if m > n orelse #2 tr < 0 orelse Int.max(#1 bl, #1 br) >= width orelse #2 br >= height then acc
                else helper (m + 1) (acc + check tr * check bl * check br)
              end
             (* x + m = 0 -> m = ~x *)
             (* y + n - m = height - 1 -> m = y + n - height + 1 *)
             val minm = Int.max (~x, y + n - height + 1)
          in
            if c_tl = 0 then acc
            else scan (n + 1) (helper (Int.max (minm, ~n + 1)) acc) (x, y)
          end
    in
      run_common input scan_func
    end
end
