package dotty.tools.repl.worksheet

import dotty.tools.dotc.ast.untpd
import dotty.tools.dotc.util.SourceFile
import dotty.tools.dotc.util.SourcePosition
import dotty.tools.dotc.util.Spans.Span

private final case class InputStatement(start: Int, end: Int, original: SourceFile):
  val source: String = original.textContent().slice(start, end)
  val position: SourcePosition = original.atSpan(Span(start, end))

  def mapPosition(generated: SourcePosition): SourcePosition =
    if !generated.exists then position
    else
      val from = math.min(start + generated.start, end)
      val to = math.min(start + generated.end, end)
      val point = math.max(from, math.min(start + generated.point, to))
      original.atSpan(Span(from, to, point))

private object WorksheetSource:
  def statements(original: SourceFile, trees: List[untpd.Tree]): List[InputStatement] =
    trees
      .filter(_.span.exists)
      .foldLeft(List.empty[InputStatement]):
        case (first :: inputs, clause: untpd.Import) if clause.span.start == clause.span.point =>
          first.copy(end = clause.span.end) :: inputs
        case (inputs, tree) => InputStatement(tree.span.start, tree.span.end, original) :: inputs
      .reverse
