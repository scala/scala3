package dotty.tools.dotc.cc

import dotty.tools.dotc.Main
import dotty.tools.dotc.reporting.StoreReporter
import dotty.tools.io.{Directory, File}
import dotty.tools.vulpix.TestConfiguration

import java.util.concurrent.{CyclicBarrier, Executors, TimeUnit}

import org.junit.Assert.assertTrue
import org.junit.Test

class SafeRefsTest:

  @Test def parallelSafeCompilations(): Unit =
    Directory.inTempDirectory { tmp =>
      val source = tmp./(File("A.scala")).toAbsolute
      source.writeAll((0 until 200).map { i =>
        s"  def f$i(x: java.io.File) = 1\n  def g$i = new Object\n"
      }.mkString("object A:\n", "", ""))

      def compile(out: Directory): Option[String] =
        val args = Array(
          "-classpath", TestConfiguration.basicClasspath,
          "-language:experimental.safe", "-color:never",
          "-d", out.toAbsolute.toString, source.toString
        )
        val reporter = Main.process(args, new StoreReporter)
        reporter.allErrors.headOption.map(_.message)

      val workers = 4
      val start = new CyclicBarrier(workers)
      val pool = Executors.newFixedThreadPool(workers)
      val parallelErrors =
        try
          val results = (0 until workers).map { i =>
            val out = tmp./(s"out$i").createDirectory()
            pool.submit(() =>
              (0 until 10).flatMap { _ =>
                start.await(1, TimeUnit.MINUTES)
                compile(out)
              }
            )
          }
          results.flatMap(_.get(3, TimeUnit.MINUTES))
        finally pool.shutdownNow()

      val sequentialError = compile(tmp./("out-after").createDirectory())
      assertTrue(s"Parallel compilations failed: ${parallelErrors.size}/40; first error: ${parallelErrors.headOption}",
        parallelErrors.isEmpty)
      assertTrue(s"Sequential compilation after parallel runs failed: $sequentialError", sequentialError.isEmpty)
    }
