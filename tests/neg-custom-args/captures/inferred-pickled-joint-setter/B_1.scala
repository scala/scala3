package p

def testJoint(m: MutSetter^, other: File^): Unit =
  m.cur = m.a
  m.cur = other // error
