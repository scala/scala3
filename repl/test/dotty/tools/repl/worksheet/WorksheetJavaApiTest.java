package dotty.tools.repl.worksheet;

import dotty.tools.dotc.interfaces.Diagnostic;
import dotty.tools.repl.worksheet.interfaces.EvaluatedWorksheet;
import dotty.tools.repl.worksheet.interfaces.WorksheetEvaluator;

import java.nio.file.Path;
import java.util.List;
import java.util.ServiceLoader;
import java.util.stream.Collectors;

import org.junit.Test;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertNotSame;
import static org.junit.Assert.assertThrows;
import static org.junit.Assert.assertTrue;

public class WorksheetJavaApiTest {
  private static String rendered(EvaluatedWorksheet evaluated) {
    return evaluated.statements().stream()
        .map(statement -> statement.summary() + "\n" + statement.details())
        .collect(Collectors.joining("\n\n"));
  }

  private static List<Path> userClasspath() {
    return List.of(Path.of("target", "worksheet-user-classes"),
        Path.of(System.getProperty("dotty.tests.classes.scalaLibrary")));
  }

  @Test
  public void evaluatesThroughJavaInterfaces() {
    List<Path> userClasspath = userClasspath();
    try (WorksheetEvaluator evaluator = new WorksheetDriver()
        .withClasspath(userClasspath)
        .withScreenWidth(100)) {
      EvaluatedWorksheet result = evaluator.evaluate(
          "java-api.worksheet.scala",
          "val answer = 21\nanswer * 2\n");

      assertTrue(result.diagnostics().isEmpty());
      assertEquals(
          """
          : Int = 21
          answer: Int = 21

          : Int = 42
          res0: Int = 42""",
          rendered(result));
      assertEquals(1, result.statements().get(1).position().startLine());
      assertEquals(userClasspath, result.classpath());
      assertThrows(UnsupportedOperationException.class, () -> result.statements().clear());
      assertThrows(UnsupportedOperationException.class, () -> result.classpath().clear());
    }
  }

  @Test
  public void configurationDoesNotMutateTheOriginalEvaluator() {
    List<Path> userClasspath = userClasspath();
    try (WorksheetEvaluator original = new WorksheetDriver()) {
      try (WorksheetEvaluator configured = original.withClasspath(userClasspath)) {
        assertNotSame(original, configured);
        assertTrue(original.evaluate("original.worksheet.scala", "1 + 1\n").classpath().isEmpty());
        assertEquals(
            userClasspath,
            configured.evaluate("configured.worksheet.scala", "1 + 1\n").classpath());
      }
    }
  }

  @Test
  public void exposesDiagnosticsThroughJavaInterfaces() {
    try (WorksheetEvaluator evaluator = new WorksheetDriver()) {
      EvaluatedWorksheet result = evaluator.evaluate(
          "java-error.worksheet.scala",
          "val answer: String = 42\n");

      assertTrue(result.statements().isEmpty());
      assertEquals(Diagnostic.ERROR, result.diagnostics().get(0).level());
      assertEquals(0, result.diagnostics().get(0).position().orElseThrow().startLine());
    }
  }

  @Test
  public void discoversTheImplementationAsAService() {
    WorksheetEvaluator evaluator = ServiceLoader
        .load(WorksheetEvaluator.class, WorksheetDriver.class.getClassLoader())
        .findFirst()
        .orElseThrow();

    try (evaluator) {
      assertEquals(WorksheetDriver.class, evaluator.getClass());
    }
  }
}
