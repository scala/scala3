package dotty.tools.sbtplugin

import com.typesafe.tools.mima.core._

object MiMaFilters {

  object Scala3Library {

    val ForwardsBreakingChanges: Map[String, Seq[ProblemFilter]] = Map(
      // Additions that require a new minor version of the library
      Versions.mimaPreviousDottyVersion -> Seq(
        ProblemFilters.exclude[DirectMissingMethodProblem]("scala.caps.package#package.freeze"),
        ProblemFilters.exclude[DirectMissingMethodProblem]("scala.caps.package#package.cap"),
        ProblemFilters.exclude[FinalClassProblem]("scala.Function1$UnliftOps$"),
        ProblemFilters.exclude[FinalClassProblem]("scala.jdk.Accumulator$AccumulatorFactoryShape$"),
        ProblemFilters.exclude[DirectMissingMethodProblem]("scala.collection.ArrayOps.iterateUntilEmpty$extension"),
        ProblemFilters.exclude[DirectMissingMethodProblem]("scala.collection.ArrayOps.scala$collection$ArrayOps$$elemTag$extension"),
        ProblemFilters.exclude[MissingFieldProblem]("scala.language#experimental.safe"),
        ProblemFilters.exclude[MissingClassProblem]("scala.language$experimental$safe$"),
        ProblemFilters.exclude[MissingFieldProblem]("scala.language#experimental.specializedTraits"),
        ProblemFilters.exclude[MissingClassProblem]("scala.language$experimental$specializedTraits$"),
        ProblemFilters.exclude[MissingFieldProblem]("scala.language#experimental.inlineTraits"),
        ProblemFilters.exclude[MissingClassProblem]("scala.language$experimental$inlineTraits$"),
        ProblemFilters.exclude[MissingFieldProblem]("scala.runtime.stdLibPatches.language#experimental.specializedTraits"),
        ProblemFilters.exclude[MissingClassProblem]("scala.runtime.stdLibPatches.language$experimental$specializedTraits$"),
        // new experimental language feature: method block end markers (SIP-77)
        ProblemFilters.exclude[MissingClassProblem]("scala.language$experimental$methodBlockEndMarkers$"),
        ProblemFilters.exclude[MissingFieldProblem]("scala.language#experimental.methodBlockEndMarkers"),
        ProblemFilters.exclude[MissingClassProblem]("scala.runtime.stdLibPatches.language$experimental$methodBlockEndMarkers$"),
        ProblemFilters.exclude[MissingFieldProblem]("scala.runtime.stdLibPatches.language#experimental.methodBlockEndMarkers"),
        // new annotation encoding capture checking's `x.except[C]` capabilities
        ProblemFilters.exclude[MissingClassProblem]("scala.annotation.internal.exceptCapability"),
            // new experimental language feature: relaxed null checks under strictEquality (SIP-79)
        ProblemFilters.exclude[MissingClassProblem]("scala.language$experimental$relaxedNullChecks$"),
        ProblemFilters.exclude[MissingClassProblem]("scala.runtime.stdLibPatches.language$experimental$relaxedNullChecks$"),
        // Range's parameter default values are now compiled by Scala 3 instead of copied from Scala 2.13, so they are no longer final
        ProblemFilters.exclude[FinalMethodProblem]("scala.collection.immutable.Range.copy$default$1"),
        ProblemFilters.exclude[FinalMethodProblem]("scala.collection.immutable.Range.copy$default$2"),
        ProblemFilters.exclude[FinalMethodProblem]("scala.collection.immutable.Range.copy$default$3"),
        ProblemFilters.exclude[FinalMethodProblem]("scala.collection.immutable.Range.copy$default$4"),
        ProblemFilters.exclude[FinalMethodProblem]("scala.collection.immutable.Range.indexOf$default$2"),
        ProblemFilters.exclude[FinalMethodProblem]("scala.collection.immutable.Range.lastIndexOf$default$2"),
        // Range `object`s are now compiled by Scala 3 instead of copied from Scala 2.13, so they are `Serializable`
        ProblemFilters.exclude[MissingTypesProblem]("scala.collection.immutable.Range$BigDecimal$"),
        ProblemFilters.exclude[MissingTypesProblem]("scala.collection.immutable.Range$BigInt$"),
        ProblemFilters.exclude[MissingTypesProblem]("scala.collection.immutable.Range$Int$"),
        ProblemFilters.exclude[MissingTypesProblem]("scala.collection.immutable.Range$Long$"),
        ProblemFilters.exclude[MissingTypesProblem]("scala.collection.immutable.Range$Partial$"),
        // `Range#Partial`, an `AnyVal`-derived class, is now compiled by Scala 3 instead of copied from Scala 2.13, so it has extra methods
        ProblemFilters.exclude[DirectMissingMethodProblem]("scala.collection.immutable.Range#Partial.by$extension"),
        ProblemFilters.exclude[DirectMissingMethodProblem]("scala.collection.immutable.Range#Partial.equals$extension"),
        ProblemFilters.exclude[DirectMissingMethodProblem]("scala.collection.immutable.Range#Partial.hashCode$extension"),
        ProblemFilters.exclude[DirectMissingMethodProblem]("scala.collection.immutable.Range#Partial.toString$extension"),
        // `object Sorting` is now compiled by Scala 3 instead of copied from Scala 2.13, so it is `Serializable`
        ProblemFilters.exclude[MissingTypesProblem]("scala.util.Sorting$"),
        // `object MurmurHash3` is now compiled by Scala 3 instead of copied from Scala 2.13, so it is `Serializable`
        ProblemFilters.exclude[MissingTypesProblem]("scala.util.hashing.MurmurHash3$"),
        // MurmurHash3 is now compiled by Scala 3 instead of copied from Scala 2.13, so it has a default value for a method that is no longer final
        ProblemFilters.exclude[FinalMethodProblem]("scala.util.hashing.MurmurHash3.productHash$default$3()Boolean"),
    ))

    val BackwardsBreakingChanges: Map[String, Seq[ProblemFilter]] = Map(
      // In general we should never have backwards incompatible changes in the library.
      // Only exceptional cases should be added here.

      // Breaking changes since last reference version
      Versions.mimaPreviousDottyVersion -> Seq(
        ProblemFilters.exclude[DirectMissingMethodProblem]("scala.None.orNull"),
        ProblemFilters.exclude[MissingTypesProblem]("scala.util.control.NonLocalReturns$ReturnThrowable"),
        // Range `object`s are now compiled by Scala 3 instead of copied from Scala 2.13, so they are final
        ProblemFilters.exclude[FinalClassProblem]("scala.collection.immutable.Range$BigDecimal$"),
        ProblemFilters.exclude[FinalClassProblem]("scala.collection.immutable.Range$BigInt$"),
        ProblemFilters.exclude[FinalClassProblem]("scala.collection.immutable.Range$Int$"),
        ProblemFilters.exclude[FinalClassProblem]("scala.collection.immutable.Range$Long$"),
        ProblemFilters.exclude[FinalClassProblem]("scala.collection.immutable.Range$Partial$"),
        // The private `Sorting.mergeSort` function has a different implementation detail
        ProblemFilters.exclude[DirectMissingMethodProblem]("scala.util.Sorting.scala$util$Sorting$$mergeSort$default$5"),
        // `MurmurHash3` is private[scala.util.hashing] so could in theory have been used externally
        ProblemFilters.exclude[DirectMissingMethodProblem]("scala.util.hashing.MurmurHash3.arrayHash(java.lang.Object,Int)Int"),
        // THIS IS FINE, IT SHOULD HAVE BEEN THIS WAY
        ProblemFilters.exclude[MissingTypesProblem]("scala.Function1$"),
        ProblemFilters.exclude[MissingTypesProblem]("scala.Function1$UnliftOps$"),
        ProblemFilters.exclude[MissingTypesProblem]("scala.Product1$"),
        ProblemFilters.exclude[MissingTypesProblem]("scala.Product2$"),
        ProblemFilters.exclude[MissingTypesProblem]("scala.collection.ArrayOps$"),
        ProblemFilters.exclude[MissingTypesProblem]("scala.jdk.Accumulator$"),
        ProblemFilters.exclude[MissingTypesProblem]("scala.jdk.Accumulator$AccumulatorFactoryShape$"),
        ProblemFilters.exclude[DirectMissingMethodProblem]("scala.Function1#UnliftOps.equals$extension"),
        ProblemFilters.exclude[DirectMissingMethodProblem]("scala.Function1#UnliftOps.hashCode$extension"),
        ProblemFilters.exclude[DirectMissingMethodProblem]("scala.Function1#UnliftOps.unlift$extension"),
        ProblemFilters.exclude[DirectMissingMethodProblem]("scala.collection.ArrayOps.iterateUntilEmpty$extension"),
        ProblemFilters.exclude[DirectMissingMethodProblem]("scala.collection.ArrayOps.scala$collection$ArrayOps$$$iterateUntilEmpty$extension"),
        ProblemFilters.exclude[DirectMissingMethodProblem]("scala.collection.ArrayOps.scala$collection$ArrayOps$$$elemTag$extension"),
        ProblemFilters.exclude[DirectMissingMethodProblem]("scala.jdk.Accumulator#AccumulatorFactoryShape.anyAccumulatorFactoryShape"),
        ProblemFilters.exclude[DirectMissingMethodProblem]("scala.jdk.Accumulator#AccumulatorFactoryShape.doubleAccumulatorFactoryShape"),
        ProblemFilters.exclude[DirectMissingMethodProblem]("scala.jdk.Accumulator#AccumulatorFactoryShape.intAccumulatorFactoryShape"),
        ProblemFilters.exclude[DirectMissingMethodProblem]("scala.jdk.Accumulator#AccumulatorFactoryShape.jDoubleAccumulatorFactoryShape"),
        ProblemFilters.exclude[DirectMissingMethodProblem]("scala.jdk.Accumulator#AccumulatorFactoryShape.jIntegerAccumulatorFactoryShape"),
        ProblemFilters.exclude[DirectMissingMethodProblem]("scala.jdk.Accumulator#AccumulatorFactoryShape.jLongAccumulatorFactoryShape"),
        ProblemFilters.exclude[DirectMissingMethodProblem]("scala.jdk.Accumulator#AccumulatorFactoryShape.longAccumulatorFactoryShape"),
        ProblemFilters.exclude[MissingFieldProblem]("scala.Function1.UnliftOps"),
        ProblemFilters.exclude[MissingFieldProblem]("scala.jdk.Accumulator.AccumulatorFactoryShape"),
        ProblemFilters.exclude[FinalMethodProblem]("scala.jdk.Accumulator.++:"),
        ProblemFilters.exclude[FinalMethodProblem]("scala.jdk.Accumulator.:++"),
        ProblemFilters.exclude[FinalMethodProblem]("scala.jdk.Accumulator.concat"),
        ProblemFilters.exclude[FinalMethodProblem]("scala.jdk.Accumulator.sizeHint$default$2"),
      )
    )
    
    val BinaryApiTracking: Seq[BinaryApiEntry] = Seq(
      // `MurmurHash3` is private[scala.util.hashing] so could in theory have been used externally
      BinaryApi.keep[ClassNoLongerCheckedProblem]("scala.util.hashing.MurmurHash3$ArrayHashing$mcB$sp"),
      BinaryApi.keep[ClassNoLongerCheckedProblem]("scala.util.hashing.MurmurHash3$ArrayHashing$mcC$sp"),
      BinaryApi.keep[ClassNoLongerCheckedProblem]("scala.util.hashing.MurmurHash3$ArrayHashing$mcD$sp"),
      BinaryApi.keep[ClassNoLongerCheckedProblem]("scala.util.hashing.MurmurHash3$ArrayHashing$mcF$sp"),
      BinaryApi.keep[ClassNoLongerCheckedProblem]("scala.util.hashing.MurmurHash3$ArrayHashing$mcI$sp"),
      BinaryApi.keep[ClassNoLongerCheckedProblem]("scala.util.hashing.MurmurHash3$ArrayHashing$mcJ$sp"),
      BinaryApi.keep[ClassNoLongerCheckedProblem]("scala.util.hashing.MurmurHash3$ArrayHashing$mcV$sp"),
      BinaryApi.keep[ClassNoLongerCheckedProblem]("scala.util.hashing.MurmurHash3$ArrayHashing$mcZ$sp"),
    )
  }

  object ScalaLibrarySJS {
    val ForwardsBreakingChanges: Map[String, Seq[ProblemFilter]] = Map(
      // Additions that require a new minor version of the library
      Versions.mimaPreviousDottyVersion -> Seq(
        // No .class files generated in the artifacts, only `scala.scalajs.*` files might be present
        ProblemFilters.exclude[MissingClassProblem]("scala.*"),
      ),
    )

    val BackwardsBreakingChanges: Map[String, Seq[ProblemFilter]] = Map(
      // We should never break backwards compatibility
      Versions.mimaPreviousDottyVersion -> Seq.empty,
    )
  }

  object TastyCore {
    val ForwardsBreakingChanges: Map[String, Seq[ProblemFilter]] = Map(
      // Additions that require a new minor version of tasty core
      Versions.mimaPreviousDottyVersion -> Seq(
      )
    )

    val BackwardsBreakingChanges: Map[String, Seq[ProblemFilter]] = Map(
      Versions.mimaPreviousDottyVersion -> Seq.empty,
    )
  }

  object Interfaces {
    val ForwardsBreakingChanges: Map[String, Seq[ProblemFilter]] = Map(
      // Additions that require a new minor version of interfaces
      Versions.mimaPreviousDottyVersion -> Seq(
        // SourceFile now has the (preferred) textContent to avoid copying to a char array
        ProblemFilters.exclude[DirectMissingMethodProblem]("dotty.tools.dotc.interfaces.SourceFile.textContent"),
      ),
    )

    val BackwardsBreakingChanges: Map[String, Seq[ProblemFilter]] = Map.empty
  }

}
