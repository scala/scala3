package tests.i27875

trait Branch[F[_]]:
  def name: String

object Branch:
  given optionBranch: Branch[Option]:
    def name = "option"
  object Syntax

object Lift:
  export Branch.given
  export Branch.Syntax
