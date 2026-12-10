//> using options -Wunused:imports

def test(list: List[Int]): Int =
  import list.{head as first}
  import list.{length as len} // warn
  import list.{addString as add} // warn
  first + list.length