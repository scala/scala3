def test(unit: Unit1, io: Object^) =
  val demand: () ->{io} Int = () => { println(io); 1 }
  unit.pickled += ("a" -> demand)
  unit.action = () => println(io)
