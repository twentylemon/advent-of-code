package specialize

/** A template's public types, `X.scala`: the match type `X[N]`, the object `X` of [[Constructors]], and [[Ops]]. */
class PublicFile(templates: Templates, template: GenericTemplate):
  import template.{name, param}

  /** {{{
    * package org.lemon.advent.lib.geometry
    *
    * import org.lemon.advent.lib.*
    * import scala.annotation.targetName
    * import scala.compiletime.{erasedValue, summonInline}
    *
    * ${copied-docs}
    * type Point[N] <: PointOps[N] = N match
    *   ...
    *
    * object Point:
    *   ...
    *
    * ${members-doc}
    * trait PointOps[N] extends Product:
    *   ...
    *
    * object PointOps:
    *   ...
    * }}}
    */
  def code: String =
    val constructors = Constructors(templates, template).code
    val ops = Ops(templates, template).code
    Seq(s"package ${template.pkg}", imports, matchType, constructors, ops).mkString("", "\n\n", "\n")

  /** {{{
    * import org.lemon.advent.lib.*
    * import scala.annotation.targetName
    * import scala.compiletime.{erasedValue, summonInline}
    * }}}
    */
  private def imports: String =
    val targetName =
      Option.unless(template.imports.exists(_.contains("targetName")))("import scala.annotation.targetName")
    (template.imports ++ targetName :+ "import scala.compiletime.{erasedValue, summonInline}").mkString("\n")

  /** The match type `X[N]`, which is `IntX` for `Int`, `LongX` for `Long`, and the template for other types. Its doc
    * is the class's, without the `@param`s.
    * {{{
    * ${copied-docs}
    * type Point[N] <: PointOps[N] = N match
    *   case Int => IntPoint & PointOps[N]
    *   case Long => LongPoint & PointOps[N]
    *   case _ => GenericPoint[N]
    * }}}
    */
  private def matchType: String =
    val doc = template.doc(template.cls).map(_.replaceAll("""\n[ \t]*\* @param\b[^\n]*""", ""))
    val cases = template.primitives.map(p => s"  case ${p.name} => ${p.name}$name & ${name}Ops[$param]") :+
      s"  case _ => Generic$name[$param]"
    (doc.toSeq ++ (s"type $name[$param] <: ${name}Ops[$param] = $param match" +: cases)).mkString("\n")
