package p

def testJoint(m: MutSetter^, other: File^): Unit =
  m.cur = m.a
  m.cur = other // error
  m.cur_=(m.a)
  m.cur_=(other) // error
  m.curPair = Pair(() => m.a.x)
  m.curPair = Pair(() => other.x) // error
  m.curPair_=(Pair(() => m.a.x))
  m.curPair_=(Pair(() => other.x)) // error
