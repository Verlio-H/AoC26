structure Common =
struct
  (* used as return type of all AoC solutions *)
  datatype ('a, 'b) result = OK of 'a | ERROR of 'b

  val strip_lf = String.translate (fn #"\n" => "" | #"\r" => "" | c => str c)

  structure DArray = DynamicArray

  structure IntSet = HashSetFn (struct
    type hash_key = int
    val hashVal = Word.fromInt
    val sameKey = (op =)
  end)
end
