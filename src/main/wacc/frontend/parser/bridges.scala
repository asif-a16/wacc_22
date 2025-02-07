package wacc.frontend.parser

import parsley.lift._
import parsley.Parsley
import parsley.position.pos
import parsley.generic._

object bridges {
  type Pos = (Int, Int)

  trait ParserBridgePos0[+R] extends ParserSingletonBridge[R] {
    def apply(pos: Pos): R
    def apply(): R = apply((0, 0))
    def apply(x: Parsley[Unit]): Parsley[R] =
      lift2((p: Pos, _) => this.apply(p), pos, x)
    override final def con: R = this.apply()
  }

  trait ParserBridgePos1[-T1, +R] extends ParserBridge1[T1, R] {
    def apply(x: T1)(pos: Pos): R
    def apply(x: T1): R = apply(x)((0, 0))
    override def apply(x: Parsley[T1]): Parsley[R] =
      lift2((p: Pos, t: T1) => this.apply(t)(p), pos, x)
  }

  trait ParserBridgePos2[-T1, -T2, +R] extends ParserBridge2[T1, T2, R] {
    def apply(x1: T1, x2: T2)(pos: Pos): R
    def apply(x1: T1, x2: T2): R = apply(x1, x2)((0, 0))
    override def apply(x1: Parsley[T1], x2: => Parsley[T2]): Parsley[R] =
      lift2(
        (p: Pos, t: (T1, T2)) => this.apply(t._1, t._2)(p),
        pos,
        lift2[T1, T2, (T1, T2)]((_, _), x1, x2)
      )
  }

  trait ParserBridgePos3[-T1, -T2, -T3, +R]
      extends ParserBridge3[T1, T2, T3, R] {
    def apply(x1: T1, x2: T2, x3: T3)(pos: Pos): R
    def apply(x1: T1, x2: T2, x3: T3): R = apply(x1, x2, x3)((0, 0))
    override def apply(
        x1: Parsley[T1],
        x2: => Parsley[T2],
        x3: => Parsley[T3]
    ): Parsley[R] =
      lift2(
        (p: Pos, t: (T1, T2, T3)) => this.apply(t._1, t._2, t._3)(p),
        pos,
        lift3[T1, T2, T3, (T1, T2, T3)]((_, _, _), x1, x2, x3)
      )
  }

  trait ParserBridgePos4[-T1, -T2, -T3, -T4, +R]
      extends ParserBridge4[T1, T2, T3, T4, R] {
    def apply(x1: T1, x2: T2, x3: T3, x4: T4)(pos: Pos): R
    def apply(x1: T1, x2: T2, x3: T3, x4: T4): R = apply(x1, x2, x3, x4)((0, 0))
    override def apply(
        x1: Parsley[T1],
        x2: => Parsley[T2],
        x3: => Parsley[T3],
        x4: => Parsley[T4]
    ): Parsley[R] =
      lift2(
        (p: Pos, t: (T1, T2, T3, T4)) => this.apply(t._1, t._2, t._3, t._4)(p),
        pos,
        lift4[T1, T2, T3, T4, (T1, T2, T3, T4)]((_, _, _, _), x1, x2, x3, x4)
      )
  }
}
