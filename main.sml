
structure AoC =
struct
  open Common

  fun run day file = let
    fun readFile file = let
      val stream = TextIO.openIn file
      fun helper acc =
        case TextIO.inputLine stream of
             SOME line => helper (line :: acc)
           | NONE => (TextIO.closeIn stream; List.rev acc)
    in
      helper []
    end
    val input = readFile file
  in
    ((case day of
         1 => Day1.run1 (List.mapPartial Int.fromString input)
       | 2 => Day2.run1 input
       | _ => ERROR "Invalid day"),
     (case day of
         1 => Day1.run2 (List.mapPartial Int.fromString input)
       | 2 => Day2.run2 input
       | _ => ERROR "Invalid day"))
  end
end
