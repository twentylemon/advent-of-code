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

  /** The templates' public types in `tree`, such as `Point[N]`. */
  def publicTypesIn(tree: Tree, param: String): Seq[Type.Apply] = tree.collect {
    case applied: Type.Apply if isOnly(applied.argClause, param) && all.exists(_.name == applied.tpe.syntax) => applied
  }

  /** The text of `tree`, with each template's public type `X[N]` as `rename("X")`. */
  def retyped(tree: Tree, param: String)(rename: String => String): String =
    patched(tree, publicTypesIn(tree, param).map(tpe => Patch(tpe.pos.start, tpe.pos.end, rename(tpe.tpe.syntax))))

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

  private val stats: Seq[Stat] = tree.collect { case p: Pkg => p.body.stats }.flatten

  /** The file's imports, without the `scala.math` type classes' `Implicits`. */
  val imports: Seq[String] = stats.collect { case imp: Import => imp.pos.text }.filterNot(isTypeClassOps)

  /** The template's class and companion. */
  val parts: Seq[Stat] = stats.filter(isPart)

  def isPart(stat: Stat): Boolean = stat match
    case cls: Defn.Class => cls.name.value == s"Generic$name"
    case obj: Defn.Object => obj.name.value == s"Generic$name"
    case _ => false

  private val companionStats: Seq[Stat] = parts.collect { case obj: Defn.Object => obj.templ.body.stats }.flatten

  /** The companion's givens and extensions. */
  val implicits: Seq[Stat] = companionStats.filter(isImplicit)

  /** The names of the methods whose only type parameter is `N`, such as `origin`. */
  val genericMethods: Set[String] = parts.flatMap(_.collect {
    case method: Defn.Def if method.paramClauseGroups.headOption.exists(g => declaresOnly(g.tparamClause, param)) =>
      method.name.value
  }).toSet

  private val params = cls.ctor.paramClauses.headOption.toSeq.flatMap(_.values)

  /** The class's public fields. */
  val fields: Seq[Param] = params.filter(param => isPublic(param.mods)).map(Param(_))

  /** Whether all the class's fields are public, so that an `X` can be pattern matched. */
  val fieldsArePublic: Boolean = fields.size == params.size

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

  /** The class's own constructor unless it's private, and the companion's public and package-private methods. */
  val constructors: Seq[Constructor] =
    val ctor =
      Constructor("apply", params.map(Param(_)), boundOf(tparam), result = None, doc = None, privateWithin = None)
    val companionMethods = companionStats.collect {
      case method: Defn.Def if isPublic(method.mods) || privateWithin(method.mods).isDefined => constructor(method)
    }
    Option.when(isPublic(cls.ctor.mods))(ctor).toSeq ++ companionMethods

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
      case Seq(clause) => clause.values.map(Param(_))
      case _ => sys.error(s"$qualified has more than one parameter list")
    val result = method.decltpe.getOrElse(sys.error(s"$qualified needs a result type"))
    Constructor(method.name.value, params, boundOf(methodParam), Some(result), doc(method), privateWithin(method.mods))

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

object Param:
  def apply(param: Term.Param): Param = Param(param.name.value, param.decltpe.get)

/** A parameter of a method or a constructor. */
case class Param(name: String, tpe: Type):
  /** The parameter's type without the `*`, if it's repeated. */
  def repeated: Option[Type] = tpe match
    case Type.Repeated(tpe) => Some(tpe)
    case _ => None

/** A way to make an `X` that the object `X` offers: `result` is the declared result type, or `None` for the class's
  * own constructor, whose result is `X[N]`, and `privateWithin` is the package it's private to, if it isn't public.
  */
case class Constructor(
    name: String,
    params: Seq[Param],
    bound: Option[String],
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

def isImplicit(stat: Stat): Boolean =
  stat.is[Defn.GivenAlias] || stat.is[Defn.Given] || stat.is[Defn.ExtensionGroup]

/** The bound on `N` in a given or an extension, such as `Integral` in `given [N: Integral]: Ordering[Point[N]]`. */
def boundOf(stat: Stat): Option[String] =
  val groups = stat match
    case alias: Defn.GivenAlias => alias.paramClauseGroups
    case instance: Defn.Given => instance.paramClauseGroups
    case group: Defn.ExtensionGroup => group.paramClauseGroup.toSeq
    case _ => Seq.empty
  groups.flatMap(_.tparamClause.values).flatMap(boundOf).headOption

def boundOf(tparam: Type.Param): Option[String] = tparam.bounds.context.headOption.map(_.syntax)

def isTypeClassOps(imp: String): Boolean = imp.matches("""import scala\.math\.\w+\.Implicits\.\*""")
