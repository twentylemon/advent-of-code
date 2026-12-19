package specialize

import sbt.{File, IO}

import scala.meta.*

object Templates:
  def read(sourceRoot: File, files: Seq[File]): Templates = Templates(files.flatMap(templatesIn(sourceRoot, _)))

  private def templatesIn(sourceRoot: File, file: File): Seq[GenericTemplate] =
    val source = IO.read(file)
    if !source.contains("@specialize") then Seq.empty
    else
      val tree = parse(source)
      val dir = IO.relativize(sourceRoot, file.getParentFile).getOrElse(sys.error(s"$file isn't under $sourceRoot"))
      tree.collect { case cls: Defn.Class => cls }.flatMap { cls =>
        cls.tparamClause.values.flatMap(tparam => specializedTo(tparam).map((tparam, _))) match
          case Seq() => None
          case Seq((tparam, names)) =>
            require(
              cls.name.value.startsWith("Generic"),
              s"${file.getName}: a @specialize class' name starts with Generic, not ${cls.name.value}",
            )
            names.foreach(p => require(Primitive.supported.contains(p), s"${file.getName}: can't specialize for $p"))
            Some(GenericTemplate(file.getName, dir, tree, cls, tparam, names.map(Primitive.supported)))
          case _ => sys.error(s"${file.getName}: ${cls.name.value} has more than one @specialize type parameter")
      }

  private def specializedTo(param: Type.Param): Option[Seq[String]] = param.mods.collectFirst {
    case Mod.Annot(init) if init.tpe.syntax == "specialize" => init.argClauses.flatMap(_.values).map(_.syntax)
  }

case class Templates(all: Seq[GenericTemplate]):
  /** The template whose class is `name`, such as `GenericPoint`. */
  def named(name: String): Option[GenericTemplate] = all.find(name == "Generic" + _.name)

  /** Whether `tree` mentions a template type, `X[N]` or `GenericX[N]`. */
  def mentionedIn(tree: Tree, param: String): Boolean = retyped(tree, param)(_ => "") != tree.pos.text

  /** The text of `tree`, with each template type, `X[N]` or `GenericX[N]`, as `rename("X")`. */
  def retyped(tree: Tree, param: String)(rename: String => String): String =
    val patches = tree.collect {
      case applied: Type.Apply if isOnly(applied.argClause, param) =>
        val name = applied.tpe.syntax.stripPrefix("Generic")
        Option.when(all.exists(_.name == name))(Patch(applied.pos.start, applied.pos.end, rename(name)))
    }
    patched(tree, patches.flatten)

/** The class `Generic<name>` in `file`, whose type parameter `tparam` is `@specialize(primitives)`, and its companion.
  * `tree` is the whole file, and `dir` is its directory relative to the source root.
  */
case class GenericTemplate(
    file: String,
    dir: String,
    tree: Source,
    cls: Defn.Class,
    tparam: Type.Param,
    primitives: Seq[Primitive],
):
  val name: String = cls.name.value.stripPrefix("Generic")
  val param: String = tparam.name.value
  val source: String = tree.pos.input.text
  val pkg: String = tree.collect { case p: Pkg => p.ref.syntax }.head

  /** The file's imports, without the `scala.math` type classes' `Implicits`. */
  val imports: Seq[String] = tree
    .collect { case p: Pkg => p.body.stats.collect { case imp: Import => imp.pos.text } }
    .flatten
    .filterNot(isTypeClassOps)
    .distinct

  val parts: Seq[Stat] = partsIn(tree)

  /** The template's class and companion, among the statements of `tree`, which is the template's file or a copy's. */
  def partsIn(tree: Source): Seq[Stat] = tree.collect { case pkg: Pkg => pkg.body.stats.filter(isPart) }.flatten

  def isPart(stat: Stat): Boolean = stat match
    case cls: Defn.Class => cls.name.value == s"Generic$name"
    case obj: Defn.Object => obj.name.value == s"Generic$name"
    case _ => false

  val companion: Option[Defn.Object] = parts.collectFirst { case obj: Defn.Object => obj }

  /** The companion's givens and extensions. */
  val implicits: Seq[Stat] = companion.toSeq.flatMap(_.templ.body.stats).filter(isImplicit)

  /** The names of the methods whose only type parameter is `N`, such as `origin`. */
  val genericMethods: Set[String] = parts.flatMap(_.collect {
    case method: Defn.Def if method.paramClauseGroups.headOption.exists(g => declaresOnly(g.tparamClause, param)) =>
      method.name.value
  }).toSet

  val fields: Seq[Term.Param] = cls.ctor.paramClauses.headOption.toSeq.flatMap(_.values)

  /** The class's public methods that don't override. */
  val methods: Seq[Defn.Def] = cls.templ.body.stats.collect {
    case method: Defn.Def if isPublic(method.mods) && !overrides(method.mods) =>
      if method.decltpe.isEmpty then sys.error(s"Generic$name.${method.name.value} needs a result type")
      method
  }

  /** The class's public methods that override and declare a result type. */
  val overriding: Seq[Defn.Def] = cls.templ.body.stats.collect {
    case method: Defn.Def if isPublic(method.mods) && overrides(method.mods) && method.decltpe.isDefined => method
  }

  /** The doc comment directly before `tree`, if it has one. */
  def doc(tree: Tree): Option[String] = docs
    .find(doc => doc.pos.end <= tree.pos.start && source.substring(doc.pos.end, tree.pos.start).trim.isEmpty)
    .map(_.text)

  private val docs =
    tree.tokens.collect { case comment: Token.Comment if comment.text.startsWith("/**") => comment }

  /** The companion's public and package-private methods that don't override, and the class's own constructor unless
    * it's private or the companion defines it as an `apply`.
    */
  val constructors: Seq[Constructor] =
    val companionMethods = companion.toSeq.flatMap(_.templ.body.stats.collect {
      case method: Defn.Def if isOffered(method.mods) => constructor(method)
    })
    val inCompanion =
      companionMethods.exists(m => m.name == "apply" && m.params.map(_.syntax) == fields.map(_.syntax))
    val ctor =
      if !isPublic(cls.ctor.mods) || inCompanion then Seq.empty
      else Seq(Constructor("apply", fields, bounds(tparam), result = None, doc = None, privateWithin = None))
    ctor ++ companionMethods

  private def constructor(method: Defn.Def): Constructor =
    val qualified = s"$file: Generic$name.${method.name.value}"
    val group = method.paramClauseGroups.headOption
    val methodParam = group
      .map(_.tparamClause)
      .filter(declaresOnly(_, param))
      .getOrElse(sys.error(s"$qualified needs the type parameter [$param]"))
      .values
      .head
    val params = group.toSeq.flatMap(_.paramClauses) match
      case Seq() => Seq.empty
      case Seq(clause) => clause.values
      case _ => sys.error(s"$qualified has more than one parameter list")
    val result = method.decltpe.getOrElse(sys.error(s"$qualified needs a result type"))
    Constructor(method.name.value, params, bounds(methodParam), Some(result), doc(method), privateWithin(method.mods))

  private def bounds(tparam: Type.Param) = tparam.bounds.context.map(_.syntax)

  private def isOffered(mods: Seq[Mod]) = !overrides(mods) && (isPublic(mods) || privateWithin(mods).isDefined)

  private def isPublic(mods: Seq[Mod]) = !mods.exists(mod => mod.is[Mod.Private] || mod.is[Mod.Protected])

  private def overrides(mods: Seq[Mod]) = mods.exists(_.is[Mod.Override])

  /** The package that `mods` make a definition private to, such as `lib` for `private[lib]`. */
  private def privateWithin(mods: Seq[Mod]): Option[String] =
    mods.collectFirst { case Mod.Private(within) if within.syntax.nonEmpty => within.syntax }

  val copies: Seq[PrimitiveCopy] = primitives.map(PrimitiveCopy(this, _))

/** The template's file for one primitive, with the [[Markers]] applied. */
case class PrimitiveCopy(template: GenericTemplate, primitive: Primitive):
  val name: String = s"${primitive.name}${template.name}"
  val source: String = Markers(template, primitive)

/** A way to make an `X` that the object `X` offers: `result` is the declared result type, or `None` for the class's
  * own constructor, whose result is `X[N]`, and `privateWithin` is the package it's private to, if it isn't public.
  */
case class Constructor(
    name: String,
    params: Seq[Term.Param],
    bounds: Seq[String],
    result: Option[Type],
    doc: Option[String],
    privateWithin: Option[String],
)

object Primitive:
  val supported: Map[String, Primitive] = Seq(
    Primitive("Int", "", summon[Integral[Int]]),
    Primitive("Long", "L", summon[Integral[Long]]),
  ).map(p => p.name -> p).toMap

/** A type a template can be copied to: the suffix for its literals, and its `Integral` instance. */
case class Primitive(name: String, suffix: String, integral: Integral[?]):
  /** The source name of the `Integral` instance, such as `scala.math.Numeric.IntIsIntegral`. */
  def integralName: String = integral.getClass.getName.stripSuffix("$").replace('$', '.')

def parse(source: String): Source = dialects.Scala3(source).parse[Source].get

def declaresOnly(clause: Type.ParamClause, param: String): Boolean = clause.values match
  case Seq(tparam) => tparam.name.value == param
  case _ => false

def isOnly(clause: Type.ArgClause, param: String): Boolean = clause.values match
  case Seq(name: Type.Name) => name.value == param
  case _ => false

def isImplicit(stat: Stat): Boolean = stat.is[Defn.GivenAlias] || stat.is[Defn.ExtensionGroup]

/** The bound on `N` in a given or an extension, such as `Integral` in `given [N: Integral]: Ordering[Point[N]]`. */
def boundOf(stat: Stat): Option[String] =
  val groups = stat match
    case alias: Defn.GivenAlias => alias.paramClauseGroups
    case group: Defn.ExtensionGroup => group.paramClauseGroup.toSeq
    case _ => Seq.empty
  groups.flatMap(_.tparamClause.values).flatMap(_.bounds.context).headOption.map(_.syntax)

def isTypeClassOps(imp: String): Boolean = imp.matches("""import scala\.math\.\w+\.Implicits\.\*""")
