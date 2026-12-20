package specialize

/** The body of a generated `inline` method for any `N`. It uses the copy for `N` where that's known, and otherwise picks
  * one at run time, by the `Integral` that the caller passes. Without a `bound` on `N` there's no `Integral`, and it
  * falls back to the template.
  * {{{
  * val point = inline erasedValue[N] match
  *   case _: Int => IntPoint.apply(x.asInstanceOf[Int], y.asInstanceOf[Int])
  *   case _: Long => LongPoint.apply(x.asInstanceOf[Long], y.asInstanceOf[Long])
  *   case _ =>
  *     val evidence = summonInline[Integral[N]]
  *     evidence match
  *       case scala.math.Numeric.IntIsIntegral => IntPoint.apply(x.asInstanceOf[Int], y.asInstanceOf[Int])
  *       case scala.math.Numeric.LongIsIntegral => LongPoint.apply(x.asInstanceOf[Long], y.asInstanceOf[Long])
  *       case _ => GenericPoint.apply[N](x, y)(using evidence)
  * point.asInstanceOf[Point[N]]
  * }}}
  */
case class Dispatch(value: String, result: String, param: String, bound: Option[String], onTemplate: String):
  def lines(copies: Seq[(Primitive, String)]): Seq[String] =
    val known = copies.map((primitive, call) => s"  case _: ${primitive.name} => $call")
    s"val $value = inline erasedValue[$param] match" +: (known ++ fallback(copies)) :+ s"$value.asInstanceOf[$result]"

  private def fallback(copies: Seq[(Primitive, String)]): Seq[String] = bound match
    case Some(bound) =>
      require(bound == "Integral", s"$onTemplate is bound by $bound, but its copies are picked by `Integral`")
      val branches = copies.map((primitive, call) => s"      case ${primitive.integralName} => $call")
      Seq("  case _ =>", s"    val evidence = summonInline[$bound[$param]]", "    evidence match") ++ branches :+
        s"      case _ => $onTemplate(using evidence)"
    case None => Seq("  case _ =>", s"    $onTemplate")
