package tests

package opaqueTypes

opaque type Permissions
 = Int
opaque type PermissionChoice
 = Int
//opaque type Permission <: Permissions & PermissionChoice = Int TODO: #112

object Foo:
  opaque type Bar
   = Int
  opaque type Handler[A] = A => Any //expected: opaque type Handler[A]
  def handle(h: Handler[Int]): Unit = () //expected: def handle(h: Handler[Int]): Unit