package spinoco.fs2.mail

import cats.Applicative
import cats.effect.{Concurrent, Ref, Resource}
import cats.syntax.all._
import fs2._
import scodec.bits.ByteVector

package object internal {

  /**
    * Behaves like [[Stream.takeThrough]], but resulting stream will not end until `predicate` yields to false,
    * draining all elements where `predicate` still yields to true.
    *
    * This is done by running the source stream in parallel to the consume stream. The messages read from the
    * source stream are then published into a synchronous queue, that blocks until the down stream reads from it.
    *
    * Once downstream finishes this synchronous queue is read until exhaustion marked by [[None]].
    *
    * If downstream is cancelled, the source is cancelled as well and the remaining elements are not drained.
    */
  def takeThroughDrain[F[_] : Concurrent, A](predicate: A => Boolean): Pipe[F, A, A] = { source =>
    Stream.eval(cats.effect.std.Queue.synchronous[F, Option[Either[Throwable, A]]]).flatMap{ feedQueue =>

      // dequeue and propagate errors to downstream
      def dequeue:Stream[F, A] = {
        Stream.fromQueueNoneTerminated(feedQueue).flatMap {
          case Left(err) => Stream.raiseError(err)
          case Right(a) => Stream.emit(a)
        }
      }

      // Finished flag, to prevent reading of the synchronous queue in case
      // the down stream consumed all data available to it.
      Stream.eval(Ref.of[F, Boolean](false)).flatMap{ finishedRef =>
        Stream.eval(Concurrent[F].start(
          source.takeThrough(predicate)
          .evalMap( a => feedQueue.offer(Some(Right(a))))
          .compile.drain.attempt.flatMap { r =>
            finishedRef.set(true) >> feedQueue.offer(r.left.toOption.map(Left(_)))
          }
        )).flatMap { fiber =>
          dequeue.onFinalizeCase {
            // When downstream was cancelled (i.e. interrupted by a timeout), draining could block for as long as
            // the source does not complete, so the source is cancelled instead and the rest of it is left unread.
            case Resource.ExitCase.Canceled => fiber.cancel
            case _ =>
              finishedRef.get.flatMap{
                case true => Applicative[F].unit
                case false => dequeue.compile.drain
              }
          }
        }
      }}
  }

  /**
    * Computes the access data which are to be send with AUTH XOAUTH2 to IMAP/SMTP server.
    *
    * @param userName     The user name of the account under which we are trying to login.
    * @param accessToken  The OAUTH2 access token.
    */
  def computeXAuth2(
    userName: String
    , accessToken: String
  ): String = {
    ByteVector.view(s"""user=${userName}\u0001auth=Bearer ${accessToken}\u0001\u0001""".getBytes("utf-8")).toBase64
  }

}