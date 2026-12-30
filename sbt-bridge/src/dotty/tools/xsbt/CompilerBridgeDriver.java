/*
 * Zinc - The incremental compiler for Scala.
 * Copyright Lightbend, Inc. and Mark Harrah
 */

package dotty.tools.xsbt;

import dotty.tools.dotc.Compiler;
import dotty.tools.dotc.Driver;
import dotty.tools.dotc.ScalacCommand;
import dotty.tools.dotc.config.Properties;
import dotty.tools.dotc.core.Contexts;
import dotty.tools.dotc.util.SourceFile;
import dotty.tools.nio.File;
import dotty.tools.nio.FileContainer;
import dotty.tools.nio.FileSystemEntry;
import scala.collection.mutable.ListBuffer;
import xsbti.Problem;
import xsbti.*;
import xsbti.compile.Output;
import xsbti.compile.CompileProgress;

import java.io.IOException;
import java.util.Collections;
import java.util.HashMap;
import java.util.Arrays;

public class CompilerBridgeDriver extends Driver {
  private final String[] scalacOptions;
  private final String[] args;

  public CompilerBridgeDriver(String[] scalacOptions, Output output) {
    super();
    this.scalacOptions = scalacOptions;

    if (!output.getSingleOutputAsPath().isPresent())
      throw new IllegalArgumentException("output should be a SingleOutput, was a " + output.getClass().getName());

    // Set the output directory, but avoid "option -d was updated" warnings
    var outputPath = output.getSingleOutputAsPath().get().toAbsolutePath().toString();
    String[] args = null;
    for (int n = 0; n < scalacOptions.length - 1; n++) {
      if (scalacOptions[n].equals("-d")) {
        args = scalacOptions.clone();
        args[n + 1] = outputPath;
        break;
      }
    }
    if (args == null) {
      args = new String[scalacOptions.length + 2];
      System.arraycopy(scalacOptions, 0, args, 0, scalacOptions.length);
      args[scalacOptions.length] = "-d";
      args[scalacOptions.length + 1] = outputPath;
    }
    this.args = args;
  }

  private static final String StopInfoError =
    "Compiler option supplied that disabled Zinc compilation.";

  /**
   * `sourcesRequired` is set to false because the context is set up with no sources
   * The sources are passed programmatically to the compiler in the form of AbstractFiles
   */
  @Override
  public boolean sourcesRequired() {
    return false;
  }

  private static VirtualFile asVirtualFile(SourceFile sourceFile, DelegatingReporter reporter,
      HashMap<String, VirtualFile> lookup) {
    return lookup.computeIfAbsent(sourceFile.path(), path -> {
      reportMissingFile(reporter, sourceFile);
      var pathBasedFile = File.getOnDisk(sourceFile.path());
      if (pathBasedFile.isDefined())
        return new FallbackPathBasedFile(sourceFile, java.nio.file.Path.of(pathBasedFile.get().path()));
      else
        return new FallbackVirtualFile(sourceFile);
    });
  }

  private static void reportMissingFile(DelegatingReporter reporter, SourceFile sourceFile) {
    String underline = String.join("", Collections.nCopies(sourceFile.path().length(), "^"));
    String message =
      sourceFile.path() + ": Missing Zinc virtual file\n" +
      underline + "\n" +
      "    Falling back to placeholder for the given source file (of class " + sourceFile.getClass().getName() + ")\n" +
      "    This is likely a bug in incremental compilation for the Scala 3 compiler.\n" +
      "    Please report it to the Scala 3 maintainers at https://github.com/scala/scala3/issues.";
    reporter.reportBasicWarning(message);
  }

  synchronized public void run(
      VirtualFile[] sources, AnalysisCallback callback, Logger log, Reporter delegate, CompileProgress progress) {
    VirtualFile[] sortedSources = new VirtualFile[sources.length];
    System.arraycopy(sources, 0, sortedSources, 0, sources.length);
    Arrays.sort(sortedSources, (x0, x1) -> x0.id().compareTo(x1.id()));

    ListBuffer<File> sourcesBuffer = new ListBuffer<>();
    HashMap<String, VirtualFile> lookup = new HashMap<>(sources.length, 0.25f);

    for (int i = 0; i < sources.length; i++) {
      VirtualFile source = sortedSources[i];
      File dottyFile = asDottyFile(source);
      sourcesBuffer.append(dottyFile);
      lookup.put(dottyFile.path(), source);
    }

    DelegatingReporter reporter = new DelegatingReporter(delegate, sourceFile -> {
      // TODO: possible situation here where we use -from-tasty and TASTy source files but
      // the reporter log is associated to a Scala source file?

      // Zinc will use the output of this function to possibly lookup a mapped virtual file,
      // e.g. convert `${ROOT}/Foo.scala` to `/path/to/Foo.scala` if it exists in the lookup map.
      VirtualFile vf = lookup.get(sourceFile.path());
      if (vf != null)
        return vf.id();
      else
        // follow Zinc, which uses the path of the source file as a fallback.
        return sourceFile.path();
    });

    ProgressCallbackImpl progressCallback = new ProgressCallbackImpl(progress);

    IncrementalCallback incCallback = new IncrementalCallback(callback, sourceFile ->
      asVirtualFile(sourceFile, reporter, lookup)
    );

    try {
      log.debug(this::infoOnCachedCompiler);

      Contexts.Context initialCtx = initCtx()
        .fresh()
        .setReporter(reporter)
        .setIncCallback(incCallback)
        .setProgressCallback(progressCallback);

      Contexts.Context context = setup(args, initialCtx).map(t -> t._2).getOrElse(() -> initialCtx);

      if (ScalacCommand.isHelpFlag(context.settings(), context.settingsState())) {
        throw new InterfaceCompileFailed(args, new Problem[0], StopInfoError);
      }

      if (!delegate.hasErrors()) {
        log.debug(this::prettyPrintCompilationArguments);
        Compiler compiler = newCompiler(context);

        doCompile(compiler, sourcesBuffer.toList(), context);

        for (xsbti.Problem problem: delegate.problems()) {
          try {
            AnalysisCallback2 callback2 = (AnalysisCallback2)callback;
            callback2.problem2(
              problem.category(),
              problem.position(),
              problem.message(),
              problem.severity(),
              true, // reported
              problem.rendered(),
              problem.diagnosticCode(),
              problem.diagnosticRelatedInformation(),
              problem.actions()
            );
          } catch (NoClassDefFoundError e) {
            callback.problem(problem.category(), problem.position(), problem.message(), problem.severity(),
              true);
          }
        }
      } else {
        delegate.printSummary();
      }

      if (delegate.hasErrors()) {
        log.debug(() -> "Compilation failed");
        throw new InterfaceCompileFailed(args, delegate.problems(), "Compilation failed");
      }
    } finally {
      reporter.dropDelegate();
    }
  }

  private static File asDottyFile(VirtualFile virtualFile) {
    if (virtualFile instanceof PathBasedFile pathBasedFile) {
      return File.getOnDisk(pathBasedFile.toPath().toString()).get();
    }

    try (java.io.InputStream input = virtualFile.input()) {
      var root = FileContainer.createInMemory("<virtual-root>");
      var result = root.getOrCreateFile(virtualFile.id(), "", FileSystemEntry.separator());
      result.writeBytes(input.readAllBytes(), false);
      return result;
    } catch (IOException e) {
      throw new IllegalArgumentException("invalid file " + virtualFile.name(), e);
    }
  }

  private String infoOnCachedCompiler() {
    String compilerId = Integer.toHexString(hashCode());
    String compilerVersion = Properties.versionString();
    return String.format("[zinc] Running cached compiler %s for Scala Compiler %s", compilerId, compilerVersion);
  }

  private String prettyPrintCompilationArguments() {
    StringBuilder builder = new StringBuilder();
    builder.append("[zinc] The Scala compiler is invoked with:");
    for (String opt: scalacOptions) {
      builder.append("\n\t");
      builder.append(opt);
    }
    return builder.toString();
  }

}
