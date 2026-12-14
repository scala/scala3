package p

class File
class PrivBox(m: File^):
  def get: File^{m} = m
class PubBox(val a: File^, val b: File^)

class Holder(val f1: File^, val f2: File^):
  val priv = PrivBox(f1)
  val pub = PubBox(f1, f2)
