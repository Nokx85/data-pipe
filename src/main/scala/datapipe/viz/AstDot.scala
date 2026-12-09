package datapipe.viz

import datapipe.ast._

/** Exporta un AST a Graphviz (DOT) para generar los diagramas del informe. */
object AstDot {

  private def esc(s: String): String = s.replace("\\", "\\\\").replace("\"", "\\\"")

  private final class Gen {
    private var n  = 0
    val sb         = new StringBuilder
    def node(label: String, shape: String, fill: String): String = {
      n += 1
      val id = "n" + n
      sb.append(s"""  $id [label="${esc(label)}", shape=$shape, style=filled, fillcolor="$fill"];\n""")
      id
    }
    def edge(a: String, b: String, label: String = ""): Unit =
      sb.append(if (label.isEmpty) s"  $a -> $b;\n" else s"""  $a -> $b [label="${esc(label)}", fontsize=9];\n""")
  }

  private def walk(g: Gen, e: Expr): String = e match {
    case Lit(v) => g.node(Pretty.value(v), "box", "#FFF2CC")
    case Col(n) => g.node("col: " + n, "box", "#D5E8D4")
    case Unary(op, x) =>
      val id = g.node(op.symbol, "ellipse", "#DAE8FC"); g.edge(id, walk(g, x)); id
    case Binary(op, l, r) =>
      val id = g.node(op.symbol, "ellipse", "#DAE8FC"); g.edge(id, walk(g, l)); g.edge(id, walk(g, r)); id
    case Call(f, args) =>
      val id = g.node(f + "()", "ellipse", "#E1D5E7"); args.foreach(a => g.edge(id, walk(g, a))); id
  }

  private def header = "digraph AST {\n  rankdir=TB;\n  node [fontname=\"Helvetica\", fontsize=11];\n  edge [fontname=\"Helvetica\"];\n"

  def expr(e: Expr): String = {
    val g = new Gen; walk(g, e)
    header + g.sb + "}\n"
  }

  def pipeline(p: Pipeline): String = {
    val g    = new Gen
    val root = g.node("Pipeline", "box3d", "#F8CECC")
    p.commands.zipWithIndex.foreach { case (c, i) =>
      val (label, children): (String, List[Expr]) = c match {
        case Filter(e)       => ("Filter", List(e))
        case Derive(n, e)    => ("Derive " + n, List(e))
        case Select(cs)      => ("Select " + cs.mkString(","), Nil)
        case Sort(c, asc)    => ("Sort " + c + (if (asc) " asc" else " desc"), Nil)
        case Limit(n)        => ("Limit " + n, Nil)
        case Summarize(f, c) => ("Summarize " + f.name + c.map("(" + _ + ")").getOrElse("()"), Nil)
      }
      val id = g.node(label, "box", "#F5F5F5")
      g.edge(root, id, (i + 1).toString)
      children.foreach(e => g.edge(id, walk(g, e)))
    }
    header + g.sb + "}\n"
  }
}
