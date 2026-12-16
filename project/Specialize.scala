import sbt.*

/** Generates `Int` and `Long` copies of generic lib types. Each `GenericX.scala` template is written
  * against `[N: Integral]`; its copies `IntX.scala` and `LongX.scala` replace `N` with the primitive,
  * so their fields and arithmetic are primitive too.
  */
object Specialize {
  private val variants = Seq("Int" -> "", "Long" -> "L")

  def generate(templateDir: File, outDir: File, names: Seq[String]): Seq[File] =
    for {
      (primitive, suffix) <- variants
      name <- names
    } yield {
      val template = IO.read(templateDir / s"Generic$name.scala")
      val out = outDir / s"$primitive$name.scala"
      IO.write(out, specialize(template, name, primitive, suffix, names))
      out
    }

  def specialize(template: String, name: String, primitive: String, suffix: String, names: Seq[String]): String = {
    val genericMethods = "def (\\w+)\\[N: Integral\\]".r.findAllMatchIn(template).map(_.group(1)).toSet
    val withoutImplicits = template.linesIterator
      .filterNot(line =>
        line == "import scala.math.Integral.Implicits.*" || line == "import scala.math.Ordering.Implicits.*"
      )
      .filterNot(_.trim.startsWith("* @tparam N"))
      .mkString("", "\n", "\n")
    val renamed = names.foldLeft(withoutImplicits) { (source, typeName) =>
      source
        .replaceAll(s"\\bGeneric$typeName\\[[^\\]]*\\]", s"$primitive$typeName")
        .replaceAll(s"\\bGeneric$typeName\\b", s"$primitive$typeName")
    }
    val monomorphic = genericMethods.foldLeft(renamed) { (source, method) =>
      source.replaceAll(s"\\b$method\\[N\\]", method)
    }
    def isComment(line: String) = Seq("*", "/**", "//").exists(line.trim.startsWith)
    val literals = monomorphic.linesIterator
      .map(line =>
        if (isComment(line)) line
        else
          line
            .replaceAll("`(-?\\d+)`", "$1" + suffix)
            .replaceAll("fromInt\\[N\\]\\((-?\\d+)\\)", "$1" + suffix)
      )
      .mkString("", "\n", "\n")
    val body = literals
      .replace("given [N: Integral]: ", "given ")
      .replace("given [N]: ", "given ")
      .replace("[N: Integral]", "")
      .replaceAll("\\bN\\b", primitive)
    s"// Generated from Generic$name.scala by project/Specialize.scala. Do not edit.\n$body"
  }
}
