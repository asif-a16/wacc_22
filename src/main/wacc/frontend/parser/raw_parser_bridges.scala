package wacc.frontend.parser

import parsley.generic.ParserSingletonBridge
import parsley.Parsley
import parsley.lift._
import wacc.frontend.parser.parse_tree._

trait RawParserBridge[T] {
  implicit val c: HasScopeable.Aux[T, Scopeable.Raw] = new HasScopeable[T] {
    type Inner = Scopeable.Raw
  }
}

trait RawParserBridge2[-A, -B, C] extends RawParserBridge[C] with ParserSingletonBridge[(A, B) => C] {
  def apply(x: A, y: B)(implicit ev: HasScopeable[C]): C
  def apply(x: Parsley[A], y: Parsley[B])(implicit ev: HasScopeable[C]): Parsley[C] = lift2(this.con, x, y)
  override final def con = this.apply(_, _)
}

trait RawParserBridge4[-A, -B, -C, -D, E] extends RawParserBridge[E] with ParserSingletonBridge[(A, B, C, D) => E] {
  def apply(w: A, x: B, y: C, z: D)(implicit ev: HasScopeable[E]): E
  def apply(w: Parsley[A], x: Parsley[B], y: Parsley[C], z: Parsley[D])(implicit ev: HasScopeable[E]): Parsley[E] = lift4(this.con, w, x, y, z)
  override final def con = this.apply(_, _, _, _)
}