package com.jcube.quickbooks

import cats.effect.GenConcurrent
import cats.effect.std.Semaphore
import cats.implicits.{catsSyntaxParallelTraverse1, toFlatMapOps, toFunctorOps}
import cats.{Parallel, Traverse}


object syntax {

  implicit final def traversableSyntax[M[_] : Parallel, T[_] : Traverse, A, B](traversable: T[A]): TraversableSyntax[M, T, A, B] = new TraversableSyntax(traversable)

  class TraversableSyntax[M[_] : Parallel, T[_] : Traverse, A, B](list: T[A]) {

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
