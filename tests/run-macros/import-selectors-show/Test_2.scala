object A:
  val x, y, z, `*` = 1

@main def Test =
  println(showImports {
    import A.*
    import A.{x as x1, y as _, z}
    import A.`*`
    ()
  })
