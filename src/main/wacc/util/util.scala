package wacc.util

import parsley.Result

implicit class ResultComposition[A, B, E](val a: A => Result[E, B])
    extends AnyVal {
  def ->>[C](b: B => Result[E, C]): A => Result[E, C] = a(_).flatMap(b)
}
