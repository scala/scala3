@main def Test =
  assert(ModuleImport.list() == java.util.List.of("a", "b"))
  assert(ModuleImport.path() == java.nio.file.Path.of("a", "b"))
  assert(ModuleImport.ten() == java.math.BigDecimal.TEN)

  assert(Transitive.logger().getName == "i20530")
  assert(Transitive.document().getChildNodes.getLength == 0)

  assert(OnDemand.date().getClass == classOf[java.util.Date])
  assert(SingleOverClash.date().getClass == classOf[java.sql.Date])
  assert(OnDemandOverClash.date().getClass == classOf[java.util.Date])
  assert(app.SamePackage.date().getClass == classOf[app.Date])
