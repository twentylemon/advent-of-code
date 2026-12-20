package specialize

/** The `specialize:` comments in a template's class and companion, which mark code for some copies only, listing them
  * by primitive:
  *   - a line ending in `// specialize: override [Int]` gets `override` in the listed copies, for methods whose
  *     signature there matches an inherited one;
  *   - a comment block opened by `// specialize: [Long]` is uncommented in the listed copies and dropped from the
  *     others;
  *   - the code after `// specialize: else` is in the template, and in the copies that the blocks before it don't list;
  *   - `// specialize: end` closes them.
  *
  * They're comments, so they aren't in the parsed tree: they're applied to the text, which is parsed afterwards.
  */
object Markers:
  def apply(template: GenericTemplate, primitive: Primitive): String =
    def isListed(listed: String) =
      val copies = listed.split(",").map(_.trim).toSet
      require(
        copies.subsetOf(template.primitives.map(_.name).toSet),
        s"${template.file}: `specialize: [$listed]` lists a type with no copy",
      )
      copies.contains(primitive.name)
    val spans = template.parts.map(stat => stat.pos.startLine to stat.pos.endLine)
    def withOverride(line: String) = line match
      case overrideIn(code, listed) if isListed(listed) => s"${code.takeWhile(_ == ' ')}override ${code.trim}"
      case overrideIn(code, _) => code
      case _ => line
    val start = (Vector.empty[String], Option.empty[Branch])
    val (lines, _) = template.source.linesIterator.zipWithIndex.foldLeft(start) {
      case ((lines, None), (line, i)) if !spans.exists(_.contains(i)) => (lines :+ line, None)
      case ((lines, branch), (line, _)) =>
        (line.trim, branch) match
          case (blockStart(listed), _) =>
            val included = isListed(listed)
            (lines, Some(Branch(included, isComment = true, isDecided = included || branch.exists(_.isDecided))))
          case (`blockElse`, Some(previous)) =>
            (lines, Some(Branch(!previous.isDecided, isComment = false, isDecided = true)))
          case (`blockElse`, None) => sys.error(s"${template.file}: `$blockElse` has no block before it")
          case (`blockEnd`, _) => (lines, None)
          case (_, Some(Branch(false, _, _))) => (lines, branch)
          case (_, Some(Branch(_, true, _))) => (lines :+ line.replaceFirst("// ", ""), branch)
          case _ => (lines :+ withOverride(line), branch)
    }
    lines.mkString("", "\n", "\n")

  /** The branch of a block that a line is in: whether the copy gets it, whether it's commented out, and whether the copy
    * has its branch by now, so that it doesn't get the `else`.
    */
  private case class Branch(isIncluded: Boolean, isComment: Boolean, isDecided: Boolean)

  private val blockStart = """// specialize: \[([^\]]*)\]""".r
  private val blockElse = "// specialize: else"
  private val blockEnd = "// specialize: end"
  private val overrideIn = """(.*\S) // specialize: override \[([^\]]*)\]""".r
