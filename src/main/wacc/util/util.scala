package wacc.util

import parsley.Result
import wacc.error.Errorable

implicit class ResultComposition[A, B, E](val a: A => Result[E, B])
    extends AnyVal {
  def ->>[C](b: B => Result[E, C]): A => Result[E, C] = a(_).flatMap(b)
}

implicit class ErrorableComposition[A](val a: Errorable[A]) extends AnyVal {
  def ->>[C](b: Errorable[A] => Errorable[C]): Errorable[C] = {
    // Pass the 'errors' from `a` to the result of the function `b`
    b(a)
  }
}
