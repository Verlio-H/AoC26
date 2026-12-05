structure Day5 =
struct
  open Common

  datatype button = Mult of int
                  | Div of int
                  | Swap of char * char
                  | Digit of int
                  | Oct

  val strip_str = String.translate (fn c => if Char.contains " []\r\n" c then "" else str c)
  fun swap_char a b = String.translate (fn c => if c = a then str b else str c)
  fun i_of_c c = if c > #"9" orelse c < #"0" then 0 else (Char.ord c) - (Char.ord #"0")
  fun parse_elem [] acc = acc
    | parse_elem input acc =
    let val (new, rest) =
      case input of
        (#"*"::d::cs)                    => (Mult (i_of_c d), cs)
      | (#"/"::d::cs)                    => (Div (i_of_c d), cs)
      | (d1:: #"-":: #">"::d2::cs)       => (Swap (d1, d2), cs)
      | (#"o":: #"c":: #"t"::cs)         => (Oct, cs)
      | (#"b":: #"k":: #"s":: #"p"::cs)  => (Div 10, cs)
      | (d::cs)                          => (Digit (i_of_c d), cs)
      | _ (* theoretically impossible *) => (Digit 0, [])
    in parse_elem rest (new::acc)
    end
  fun traverse cutoff set buttons current count button =
    (IntSet.add (set, current);
    let val new_value =
        case button of
             Mult x => current * x
           | Div x => current div x
           | Digit x => current * 10 + x
           | Oct => Option.getOpt (Int.fromString (Int.fmt StringCvt.OCT current), 0)
           | Swap (a, b) => Option.getOpt (Int.fromString (swap_char a b (Int.toString current)), 0)
    in
      if cutoff (new_value, set, count) then ()
      else List.app (traverse cutoff set buttons new_value (count + 1)) buttons
    end)
  fun run_common cutoff input : (int, string) result =
    let val set = IntSet.mkEmpty (256) val buttons = parse_elem (String.explode (strip_str (String.concat input))) []
    in List.app (traverse cutoff set buttons 0 0) buttons; OK (IntSet.fold (op +) 0 set)
    end
  val run1 = run_common (fn (_, _, c) => c >= 3)
  val run2 = run_common (fn (v, s, _) => v >= 10000 orelse IntSet.member (s, v))
end
