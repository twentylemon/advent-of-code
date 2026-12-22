package specialize

import scala.meta.*

/** Rewrites a template's code for its copy for `primitive`:
  *   - drops the type parameter clauses that declare only `N`, such as `[N: Integral]` on the class and `[N]` on the
  *     companion's methods, and `[N]` from calls to those methods, such as `origin[N]`;
  *   - replaces the type `N` with the primitive, and `GenericX` with `IntX`, also where the type is `GenericX[N]`;
  *   - turns backtick literals into plain ones, and `fromInt(expr)` into `(expr)`.
  */
class Rewriter(templates: Templates, template: GenericTemplate, primitive: Primitive):
  import template.param

  /** The rewritten text of `tree`. */
  def apply(tree: Tree): String = patched(tree, patches(tree))

  def patches(tree: Tree): Seq[Patch] = tree match
    // `given [N: Integral]: T = ...` becomes `given T = ...`
    case alias: Defn.GivenAlias
        if alias.paramClauseGroups.headOption.exists(g => declaresOnly(g.tparamClause, param)) =>
      val clause = alias.paramClauseGroups.head.tparamClause
      Patch(clause.pos.start, alias.decltpe.pos.start, "") +: (patches(alias.decltpe) ++ patches(alias.body))

    // `given [N: Integral]: T with` becomes `given T with`
    case instance: Defn.Given
        if instance.paramClauseGroups.headOption.exists(g => declaresOnly(g.tparamClause, param)) =>
      val clause = instance.paramClauseGroups.head.tparamClause
      Patch(clause.pos.start, instance.templ.pos.start, "") +: patches(instance.templ)

    case clause: Type.ParamClause if declaresOnly(clause, param) => Seq(replace(clause, ""))

    case Term.ApplyType.After_4_6_0(Term.Name(method), targs)
        if template.genericMethods(method) && isOnly(targs, param) =>
      Seq(replace(targs, ""))

    case apply: Term.Apply if apply.fun.syntax == "fromInt" || apply.fun.syntax == s"fromInt[$param]" =>
      apply.argClause.values match
        case Seq(literal: Lit.Int) => Seq(replace(apply, literal.syntax + primitive.suffix))
        case Seq(arg) =>
          Patch(apply.pos.start, arg.pos.start, "(") +: Patch(arg.pos.end, apply.pos.end, ")") +: patches(arg)
        case _ => sys.error(s"fromInt with more than one argument: ${apply.syntax}")

    case Type.Apply.After_4_6_0(Type.Name(CopyOf(copy)), targs) if isOnly(targs, param) => Seq(replace(tree, copy))
    case name: Type.Name if name.value == param => Seq(replace(name, primitive.name))
    case name @ Type.Name(CopyOf(copy)) => Seq(replace(name, copy))
    case name @ Term.Name(CopyOf(copy)) => Seq(replace(name, copy))
    case name: Term.Name if name.value.matches("-?\\d+") => Seq(replace(name, name.value + primitive.suffix))

    case _ => tree.children.flatMap(patches)

  private def replace(tree: Tree, text: String) = Patch(tree.pos.start, tree.pos.end, text)

  /** The copy's name for a template's name, such as `IntPoint` for `GenericPoint`. */
  private object CopyOf:
    def unapply(name: String): Option[String] = templates.named(name).map { named =>
      require(
        named.primitives.contains(primitive),
        s"${template.file} uses Generic${named.name}, which has no ${primitive.name} copy",
      )
      primitive.name + named.name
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
