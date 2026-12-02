structure Day2 =
struct
  open Common

  val modulo = 6
  fun map_char c =
    case c of
        #"r" => SOME 0
      | #"o" => SOME 1
      | #"y" => SOME 2
      | #"g" => SOME 3
      | #"b" => SOME 4
      | #"v" => SOME 5
      | _ => NONE

  fun run1 [] = ERROR "Empty file"
    | run1 (input::rest) =
    let 
      fun diff pos prev =
        let
          val value = (pos - prev) mod modulo
        in
          if value = 0 then modulo
          else value
        end
      fun travel (_, (n, ERROR e)) = (n, ERROR e)
        | travel (c, (pos, OK count)) =
          if c = #"\n" then (pos, OK count)
          else case map_char c of
                  NONE => (pos, ERROR ("Invalid char: " ^ (String.str c)))
                | SOME n => (n, OK (count + diff n pos))
    in
      if rest <> [] then ERROR "File should only contain one line"
      else #2 (List.foldl travel (0, OK 0) (String.explode input))
    end

  fun run2 [] = ERROR "Empty file"
    | run2 (input::rest) =
    let
      val arr = Array.array (modulo, 0)
      fun add1 arr x = Array.update (arr, x, Array.sub (arr, x) + 1)
      fun helper curridx =
        let
          val nextidx = (curridx - 1) mod modulo
          val value = Array.sub (arr, curridx) * modulo
        in
          if nextidx = 0 then value
          else 
            let val child_amount = helper nextidx in
              if child_amount = 0 then value
              else child_amount + value - 1
            end
        end
    in
      if rest <> [] then ERROR "File should only contain one line"
      else (
        List.app (fn c => case map_char c of NONE => () | SOME x => add1 arr x) (String.explode input);
        OK (helper 0)
      )
    end
end
