package com.jcube.quickbooks

import cats.effect.GenConcurrent
import cats.effect.std.Semaphore
import cats.implicits.{catsSyntaxParallelTraverse1, toFlatMapOps, toFunctorOps}
import cats.{Parallel, Traverse}


object syntax {

  implicit final def traversableSyntax[M[_] : Parallel, T[_] : Traverse, A, B](traversable: T[A]): TraversableSyntax[M, T, A, B] = new TraversableSyntax(traversable)

  class TraversableSyntax[M[_] : Parallel, T[_] : Traverse, A, B](list: T[A]) {

    /** Traverses `list` in parallel, running at most `parallelism` effects concurrently.
      *
      * A [[Semaphore]] with `parallelism` permits throttles the traversal so that a large
      * collection does not swamp the downstream API (rate limits, connection pool). Results are
      * collected back into the original shape `T[B]`.
      *
      * @param parallelism    maximum number of `action`s in flight at once
      * @param action         effect to run per element
      * @param genConcurrent  required only to allocate the semaphore
      *
      * @note Permits are acquired/released manually rather than via `sem.permit`, so a failed or
      *       cancelled `action` leaks a permit and can eventually deadlock the traversal.
      *       Prefer `list.parTraverseN(parallelism)(action)` from cats-effect.
      */
    def safeParTraverse(parallelism: Int)(action: A => M[B])(implicit genConcurrent: GenConcurrent[M, Throwable]): M[T[B]] =
      Semaphore[M](parallelism).flatMap { sem =>
        list.parTraverse { a =>
          for {
            _ <- sem.acquire
            result <- action(a)
            _ <- sem.release
          } yield result
        }
      }
  }
}
