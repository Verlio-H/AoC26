structure Day4 =
struct
  open Common
  structure DArray = DynamicArray

  fun eq_or_ques a b = a = b orelse b = #"?" orelse a = #"?"
  fun push vec x = DArray.update (vec, DArray.bound vec + 1, x)
  fun pop vec x = DArray.truncate (vec, DArray.bound vec)
  fun search _ _ [] = true
    | search vec i (x::rest) =
    if i > DArray.bound vec then
      if eq_or_ques x (DArray.sub (vec, 0)) then search vec 0 (x::rest)
      else false
    else if x = DArray.sub (vec, i) orelse x = #"?" then search vec (i + 1) rest
    else if DArray.sub (vec, i) = #"?" then (
      DArray.update (vec, i, x);
      if search vec (i + 1) rest then true
      else (DArray.update (vec, i, #"?"); false)
    ) else false
  fun search_parent _ [] = true
    | search_parent vec (x::rest) =
    if DArray.bound vec >= 0 andalso eq_or_ques x (DArray.sub (vec, 0)) andalso search vec 0 (x::rest) then true
    else (push vec x; search_parent vec rest)
  fun eval_str (str, acc) =
    let 
      val vec = DArray.array (String.size str, #"?")
    in
      acc + (search_parent vec (String.explode (strip_lf str)); DArray.bound vec + 1)
    end

  fun run1 input = OK (List.foldl eval_str 0 input)

  fun run2 input = OK (eval_str (String.concat input, 0))


end
