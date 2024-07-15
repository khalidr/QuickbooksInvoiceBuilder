package com.jcube

import cats.MonadError
import com.jcube.quickbooks.model.AppError

package object quickbooks {
  type ErrorF[F[_]] = MonadError[F, AppError]
}
