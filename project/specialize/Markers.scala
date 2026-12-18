package specialize

/** The `specialize:` comments in a template's class and companion, which mark code for some copies only, listing them
  * by primitive:
  *   - a line ending in `// specialize: override [Int]` gets `override` in the listed copies, for methods whose
  *     signature there matches an inherited one;
  *   - a comment block opened by `// specialize: [Long]` and closed by `// specialize: end` is uncommented in the
  *     listed copies and dropped from the others;
  *   - a line ending in `// specialize: template` is in the template only, such as the conversion of the template's
  *     own class to its public type.
  *
  * They're comments, so they aren't in the parsed tree: they're applied to the text, which is parsed afterwards.
  */
object Markers:
  /** The template's file, with the markers applied for `primitive`. */
  def apply(template: Template, primitive: Primitive): String =
    def isListed(primitives: String) =
      val copies = primitives.split(",").map(_.trim).toSet
      require(
        copies.subsetOf(template.primitives.map(_.name).toSet),
        s"${template.file}: `specialize: [$primitives]` lists a type with no copy"
      )
      copies.contains(primitive.name)
    val spans = template.parts.map(stat => stat.pos.startLine to stat.pos.endLine)
    val start = (Vector.empty[String], Option.empty[Boolean])
    val (lines, _) = template.source.linesIterator.zipWithIndex.foldLeft(start) {
      case ((lines, block), (line, i)) if !spans.exists(_.contains(i)) => (lines :+ line, block)
      case ((lines, block), (line, _)) =>
        (line.trim, block) match
          case (blockStart(primitives), _) => (lines, Some(isListed(primitives)))
          case (`blockEnd`, _) => (lines, None)
          case (_, Some(included)) => (if included then lines :+ line.replaceFirst("// ", "") else lines, block)
          case _ if line.endsWith(templateOnly) => (lines, None)
          case _ =>
            line match
              case overrideIn(code, primitives) =>
                val indent = code.takeWhile(_ == ' ')
                (lines :+ (if isListed(primitives) then s"${indent}override ${code.trim}" else code), None)
              case _ => (lines :+ line, None)
    }
    lines.mkString("", "\n", "\n")

  private val blockStart = """// specialize: \[([^\]]*)\]""".r
  private val blockEnd = "// specialize: end"
  private val templateOnly = " // specialize: template"
  private val overrideIn = """(.*\S) // specialize: override \[([^\]]*)\]""".r
