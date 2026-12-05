
structure AoC =
struct
  open Common

  fun run day file =
    let
      fun readFile file =
        let
          val stream = TextIO.openIn file
          fun helper acc =
            case TextIO.inputLine stream of
                 SOME line => helper (line :: acc)
               | NONE      => (TextIO.closeIn stream; List.rev acc)
        in
          helper []
        end
      val input = readFile file
      fun invalid _ = ERROR "Invalid day"
      val funcs =
        case day
          of 1 => (Day1.run1, Day1.run2)
           | 2 => (Day2.run1, Day2.run2)
           | 3 => (Day3.run1, Day3.run2)
           | 4 => (Day4.run1, Day4.run2)
           | 5 => (Day5.run1, Day5.run2)
           | _ => (invalid, invalid)
    in
      (#1 funcs input, #2 funcs input)
    end
end
