sealed trait Release
case object R3 extends Release
case object R4 extends Release

sealed trait Feature[-R]
final case class Backport[X <: Release](n: Int)
  extends Feature[X match { case R3.type => X; case R4.type => X }]
final case class New(n: Int) extends Feature[R4.type]

def read(f: Feature[R4.type]): Int = f match
  case New(n) => n
