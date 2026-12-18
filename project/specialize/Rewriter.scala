package specialize

import scala.meta.{Template as _, *}

/** Rewrites a template's code for its copy for `primitive`, or, without one, for its public types. Both:
  *   - drop the type parameter clauses that declare only `N`, such as `[N: Integral]` on the class and `[N]` on the
  *     companion's methods;
  *   - read a template type `GenericX[N]` in a type as the public `X[N]`, which is `X[Int]` in the `Int` copy.
  *
  * A copy also:
  *   - replaces the type `N` with the primitive, and `GenericX` elsewhere (definitions, constructor calls) with `IntX`;
  *   - turns backtick literals into plain ones, and `fromInt(expr)` into `(expr)`;
  *   - drops `[N]` from calls to the templates' methods whose only type parameter was `N`.
  */
class Rewriter(templates: Templates, template: Template, primitive: Option[Primitive]):
  private val param = template.param
  private val target = primitive.fold(param)(_.name)
  private val suffix = primitive.fold("")(_.suffix)

  /** The rewritten text of `tree`, which is in `source`, with the `extra` patches inside it. */
  def apply(tree: Tree, source: String, extra: Seq[Patch] = Nil): String =
    applyPatches(source, tree.pos.start, tree.pos.end, patches(tree, source) ++ extra)

  def patches(tree: Tree, source: String): Seq[Patch] = tree match
    // `given [N: Integral]: T = ...` becomes `given T = ...`
    case alias: Defn.GivenAlias
        if alias.paramClauseGroups.headOption.exists(g => declaresOnly(g.tparamClause, param)) =>
      val clause = alias.paramClauseGroups.head.tparamClause
      Patch(clause.pos.start, alias.decltpe.pos.start, "") +:
        (patches(alias.decltpe, source) ++ patches(alias.body, source))

    case clause: Type.ParamClause if declaresOnly(clause, param) => Seq(replace(clause, ""))

    // in a type, a template type reads as the public match type, which reduces to the copy
    case applied: Type.Apply if templates.named(applied.tpe.syntax).isDefined =>
      require(isOnly(applied.argClause, param), s"template type with arguments other than $param: ${applied.syntax}")
      Seq(replace(applied, s"${applied.tpe.syntax.stripPrefix("Generic")}[$target]"))

    case _ if primitive.isEmpty => tree.children.flatMap(patches(_, source))

    case apply: Term.Apply if apply.fun.syntax == "fromInt" || apply.fun.syntax == s"fromInt[$param]" =>
      apply.argClause.values match
        case List(literal: Lit.Int) => Seq(replace(apply, literal.syntax + suffix))
        case List(arg) =>
          Patch(apply.pos.start, arg.pos.start, "(") +: Patch(arg.pos.end, apply.pos.end, ")") +: patches(arg, source)
        case _ => sys.error(s"fromInt with more than one argument: ${apply.syntax}")

    // `GenericX[N](...)` constructs the copy itself
    case applyType: Term.ApplyType if methodName(applyType.fun).flatMap(renamed).isDefined =>
      Seq(replace(applyType, renamed(methodName(applyType.fun).get).get))

    case applyType: Term.ApplyType
        if isOnly(applyType.targClause, param) && methodName(applyType.fun).exists(templates.genericMethods) =>
      replace(applyType.targClause, "") +: patches(applyType.fun, source)

    case name: Type.Name if name.value == param => Seq(replace(name, target))
    case name: Type.Name if renamed(name.value).isDefined => Seq(replace(name, renamed(name.value).get))
    case name: Term.Name if renamed(name.value).isDefined => Seq(replace(name, renamed(name.value).get))
    case name: Term.Name if name.value.matches("-?\\d+") => Seq(replace(name, name.value + suffix))

    case _ => tree.children.flatMap(patches(_, source))

  private def replace(tree: Tree, text: String) = Patch(tree.pos.start, tree.pos.end, text)

  private def methodName(fun: Term): Option[String] = fun match
    case name: Term.Name => Some(name.value)
    case select: Term.Select => Some(select.name.value)
    case _ => None

  /** The copy's name for the template class `name`, if it is one, such as `IntPoint` for `GenericPoint`. */
  private def renamed(name: String) = templates.named(name).map { named =>
    require(
      named.primitives.exists(_.name == target),
      s"${template.file} uses Generic${named.name}, which has no $target copy"
    )
    target + named.name
  }

/** Replaces the text from `start` until `end` with `text`. */
case class Patch(start: Int, end: Int, text: String)

/** The text of `source` from `from` until `until`, with the patches applied. */
def applyPatches(source: String, from: Int, until: Int, patches: Seq[Patch]): String =
  val sorted = patches.sortBy(p => (p.start, p.end))
  sorted.zip(sorted.drop(1)).foreach { case (a, b) =>
    require(a.end <= b.start, s"overlapping patches $a and $b")
  }
  sorted.foldRight(source.substring(from, until))((patch, text) =>
    text.substring(0, patch.start - from) + patch.text + text.substring(patch.end - from)
  )
