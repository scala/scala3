//> using options -Yexplicit-nulls

def meth: Array[Int] | Null = Array.tabulate(10)(identity)

def usage: Array[Int] =
  val res = meth
  if res == null then Array.empty[Int] else res
