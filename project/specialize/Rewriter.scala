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
  *   - drops `[N]` from calls to a template's methods whose only type parameter is `N`, called from the template or
  *     through its name, such as `origin[N]` or `GenericPoint.origin[N]`.
  */
class Rewriter(templates: Templates, template: Template, primitive: Option[Primitive]):
  private val param = template.param
  private val target = primitive.fold(param)(_.name)

  /** The rewritten text of `tree`, with the `extra` patches inside it. */
  def apply(tree: Tree, extra: Seq[Patch] = Seq.empty): String = patched(tree, patches(tree) ++ extra)

  def patches(tree: Tree): Seq[Patch] = tree match
    // `given [N: Integral]: T = ...` becomes `given T = ...`
    case alias: Defn.GivenAlias
        if alias.paramClauseGroups.headOption.exists(g => declaresOnly(g.tparamClause, param)) =>
      val clause = alias.paramClauseGroups.head.tparamClause
      Patch(clause.pos.start, alias.decltpe.pos.start, "") +: (patches(alias.decltpe) ++ patches(alias.body))

    case clause: Type.ParamClause if declaresOnly(clause, param) => Seq(replace(clause, ""))

    // in a type, a template type reads as the public match type, which reduces to the copy
    case applied: Type.Apply if templates.named(applied.tpe.syntax).isDefined =>
      require(isOnly(applied.argClause, param), s"template type with arguments other than $param: ${applied.syntax}")
      Seq(replace(applied, s"${applied.tpe.syntax.stripPrefix("Generic")}[$target]"))

    case _ => primitive.fold(tree.children.flatMap(patches))(copyPatches(tree, _))

  private def copyPatches(tree: Tree, primitive: Primitive): Seq[Patch] = tree match
    case apply: Term.Apply if apply.fun.syntax == "fromInt" || apply.fun.syntax == s"fromInt[$param]" =>
      apply.argClause.values match
        case Seq(literal: Lit.Int) => Seq(replace(apply, literal.syntax + primitive.suffix))
        case Seq(arg) =>
          Patch(apply.pos.start, arg.pos.start, "(") +: Patch(arg.pos.end, apply.pos.end, ")") +: patches(arg)
        case _ => sys.error(s"fromInt with more than one argument: ${apply.syntax}")

    case applyType: Term.ApplyType =>
      applyType.fun match
        // `GenericX[N](...)` constructs the copy itself
        case Term.Name(CopyOf(copy)) => Seq(replace(applyType, copy))
        case fun if isOnly(applyType.targClause, param) && isGenericMethod(fun) =>
          replace(applyType.targClause, "") +: patches(fun)
        case _ => applyType.children.flatMap(patches)

    case name: Type.Name if name.value == param => Seq(replace(name, primitive.name))
    case name @ Type.Name(CopyOf(copy)) => Seq(replace(name, copy))
    case name @ Term.Name(CopyOf(copy)) => Seq(replace(name, copy))
    case name: Term.Name if name.value.matches("-?\\d+") => Seq(replace(name, name.value + primitive.suffix))

    case _ => tree.children.flatMap(patches)

  private def replace(tree: Tree, text: String) = Patch(tree.pos.start, tree.pos.end, text)

  private def isGenericMethod(fun: Term) = fun match
    case name: Term.Name => template.genericMethods(name.value)
    case Term.Select(owner: Term.Name, name) => templates.named(owner.value).exists(_.genericMethods(name.value))
    case _ => false

  /** The copy's name for a template's name, such as `IntPoint` for `GenericPoint`. */
  private object CopyOf:
    def unapply(name: String): Option[String] = templates.named(name).map { named =>
      require(
        named.primitives.exists(_.name == target),
        s"${template.file} uses Generic${named.name}, which has no $target copy",
      )
      target + named.name
    }

case class Patch(start: Int, end: Int, text: String)

/** The text of `tree`, with the patches applied. */
def patched(tree: Tree, patches: Seq[Patch]): String =
  val from = tree.pos.start
  patched(tree.pos.text, patches.map(p => p.copy(start = p.start - from, end = p.end - from)))

/** `code` with the patches applied. */
def patched(code: String, patches: Seq[Patch]): String =
  val sorted = patches.sortBy(p => (p.start, p.end))
  sorted.zip(sorted.drop(1)).foreach { case (a, b) =>
    require(a.end <= b.start, s"overlapping patches $a and $b")
  }
  sorted.foldRight(code)((patch, text) => text.substring(0, patch.start) + patch.text + text.substring(patch.end))
