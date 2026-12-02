structure Day1 =
struct
  open Common

  fun run_common input_strings compare_op =
    let
      val input = List.mapPartial Int.fromString input_strings
      fun addCounts table []      = ()
        | addCounts table (x::xs) = (
          case HashTable.find table x of
               SOME value => HashTable.insert table (x, value + 1)
             | NONE       => HashTable.insert table (x, 1);
          addCounts table xs
        )
      val table = HashTable.mkTable (Word.fromInt, op =) (32, Fail "Key not found")
      (* Kind of a cursed solution: removing the n extreme elements from the table
       * to find max/min 3 *)
      fun removeLargest table =
        let
          fun compare (i, value, (acci, acc)) =
            if acci < 0 orelse compare_op (value, acc) then (i, value)
            else (acci, acc)
          val (max, _) = HashTable.foldi compare (~1, 0) table 
        in
          if HashTable.numItems table = 0 then raise Fail "Empty HashTable"
          else HashTable.remove table max;
          max
        end
    in
      addCounts table input;
      if HashTable.numItems table < 3 then ERROR "Must have at least 3 different ids"
      else OK (removeLargest table * removeLargest table * removeLargest table)
    end

  fun run1 input = run_common input (op >)
  fun run2 input = run_common input (op <)
end
