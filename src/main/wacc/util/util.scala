package wacc.util

import parsley.Result
import wacc.error.Errorable

/** Provides composition for functions that return a Result.
  * @param a
  *   A function that takes a value of type A and returns a Result of type E or
  *   B.
  */
implicit class ResultComposition[A, B, E](val a: A => Result[E, B])
    extends AnyVal {

  /** Composes two functions that return a Result.
    * @param b
    *   A function that takes a value of type B and returns a Result of type E
    *   or C.
    * @return
    *   A function that takes a value of type A and returns a Result of type E
    *   or C.
    */
  def ->>[C](b: B => Result[E, C]): A => Result[E, C] = a(_).flatMap(b)
}

/** Provides composition for Errorable values.
  * @param a
  *   An Errorable value of type A.
  */
implicit class ErrorableComposition[A](val a: Errorable[A]) extends AnyVal {

  /** Composes two Errorable values.
    * @param b
    *   A function that takes an Errorable value of type A and returns an
    *   Errorable value of type C.
    * @return
    *   An Errorable value of type C.
    */
  def ->>[C](b: Errorable[A] => Errorable[C]): Errorable[C] = b(a)
}

/** Returns the minimum of two values of type T.
  */
def min[T: Ordering](x: T, y: T): T =
  if summon[Ordering[T]].lt(x, y) then x else y

/** Returns the maximum of two values of type T.
  */
def max[T: Ordering](x: T, y: T): T =
  if summon[Ordering[T]].gt(x, y) then x else y
