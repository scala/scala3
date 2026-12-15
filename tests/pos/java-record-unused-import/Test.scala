//> using options -Wunused:imports -Werror

def extract(x: Any): Int =
  import records.Outer
  x match
    case Outer.R(n) => n
    case _          => 0

object RecordAliases:
  type Fixed = records.Outer.Generic[String]

def extractAliasedRecord(x: Any): Any =
  import RecordAliases.Fixed
  x match
    case Fixed(value) => value
    case _            => 0
