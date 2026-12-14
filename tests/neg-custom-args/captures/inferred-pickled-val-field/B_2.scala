package q
import p.*

def useBoth(a: Counter^, b: Ref^): Unit = ()
def useRefs(a: Ref^, b: Ref^): Unit = ()
def useHolderRef(a: Holder^, b: Ref^): Unit = ()

def testOk(c: Counter^, h: Holder^) =
  val _: Ref^{c} = c.count
  val _: Ref^{c.count} = c.count
  val _: Ref^{c} = c.blockCount
  val _: Ref^{c.blockCount} = c.blockCount
  val _: () ->{c} Unit = c.incr
  val _: () ->{c.count} Unit = c.incr
  val _: () ->{c.rd} Int = c.read
  val _: () ->{c.count.rd} Int = c.read
  val _: Ref^{h} = h.alias
  val _: () ->{h.rd} Int = h.roAlias

def testSep(c: Counter^, h: Holder^) =
  useBoth(c, c.count)               // error
  useBoth(c, c.blockCount)          // error
  useRefs(c.count, c.count)         // error
  useHolderRef(h, h.alias)          // error
  useRefs(h.field, h.alias)         // error
