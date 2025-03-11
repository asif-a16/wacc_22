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

/** A container class that holds an optional element of type `T`. Provides
  * methods to push an element into the container and pop an element from it.
  *
  * @tparam T
  *   the type of the element to be stored in the container
  */
class OptUnit[T] {
  private var element: Option[T] = None

  /** Pushes an element onto the optutil.
    *
    * @param e
    *   the element to be pushed onto the stack
    */
  def push(e: T): Unit = element = Some(e)

  /** Checks if the element is defined.
    *
    * @return
    *   true if the element is defined, false otherwise.
    */
  def exists: Boolean = element.isDefined

  /** Pops an element from the optutil. If the optutil is empty, throws an
    * exception.
    *
    * @return
    *   the element that was popped from the optutil
    */
  def pop(): T = element match {
    case Some(e) => element = None; e
    case None    => throw new NoSuchElementException("pop on empty optutil")
  }

  /** Retrieves the element if it exists, otherwise throws a
    * NoSuchElementException.
    *
    * @return
    *   the element of type T if it exists
    * @throws NoSuchElementException
    *   if the element is None
    */
  def peek(): T = element match {
    case Some(e) => e
    case None    => throw new NoSuchElementException("peek on empty optutil")
  }
}
