package spinoco.fs2.mail.imap

import cats.effect.{IO, Ref}
import cats.effect.unsafe.implicits.global
import com.comcast.ip4s.{IpAddress, SocketAddress}
import fs2._
import fs2.io.net.Socket
import org.scalacheck.Properties
import org.scalacheck.Prop._
import shapeless.tag

import java.nio.channels.InterruptedByTimeoutException
import java.util.concurrent.TimeoutException
import scala.collection.immutable.NumericRange
import scala.concurrent.duration._

object IMAPClientTimeoutSpec extends Properties("IMAPClient.timeout") {

  /**
    * Socket that replies with the supplied chunks, one per read, and then never responds again.
    *
    * @param responses  Chunks returned by the reads, in order.
    * @param failWrites When true, every write fails, otherwise every write succeeds immediately.
    */
  def stallingSocket(responses: List[String], failWrites: Boolean): IO[Socket[IO]] = {
    Ref.of[IO, List[String]](responses).map { script =>
      new Socket[IO] {
        def read(maxBytes: Int): IO[Option[Chunk[Byte]]] =
          script.modify {
            case next :: rest => rest -> IO.pure(Some(Chunk.array(next.getBytes)))
            case Nil => Nil -> IO.never[Option[Chunk[Byte]]]
          }.flatten

        def readN(numBytes: Int): IO[Chunk[Byte]] = read(numBytes).map(_.getOrElse(Chunk.empty))
        def reads: Stream[IO, Byte] = Stream.repeatEval(read(1024)).unNoneTerminate.unchunks
        def endOfInput: IO[Unit] = IO.unit
        def endOfOutput: IO[Unit] = IO.unit
        def isOpen: IO[Boolean] = IO.pure(true)
        def remoteAddress: IO[SocketAddress[IpAddress]] = IO.raiseError(new Throwable("not supported"))
        def localAddress: IO[SocketAddress[IpAddress]] = IO.raiseError(new Throwable("not supported"))
        def write(bytes: Chunk[Byte]): IO[Unit] = if (failWrites) IO.raiseError(new Throwable("write failed")) else IO.unit
        def writes: Pipe[IO, Byte, Nothing] = _.chunks.foreach(write)
      }
    }
  }

  val greeting = "* OK IMAP ready\r\n"

  // Fetch response that announces 100 bytes of header but delivers only part of them.
  val partialFetch = "* 1 FETCH (UID 5 BODY[HEADER] {100}\r\nSubject: partial\r\n"

  val headersRange: NumericRange[Long] = NumericRange(5L, 5L, 1L)

  val inbox = tag[MailboxName]("INBOX")

  // Compile-only: the timeouts have defaults and follow the original parameters, so existing calls still compile.
  def sourceCompatible(socket: Socket[IO]): List[Stream[IO, IMAPClient[IO]]] = List(
    IMAPClient.mk[IO](socket)
    , IMAPClient.mk[IO](socket, 32 * 1024, 64)
  )

  def run[A](
    responses: List[String]
    , readTimeout: FiniteDuration
    , failWrites: Boolean = false
  )(f: IMAPClient[IO] => IO[A]): Either[Throwable, A] = {
    Stream.eval(stallingSocket(responses, failWrites))
    .flatMap(IMAPClient.mk[IO](_, sendTimeout = 1.second, readTimeout = readTimeout))
    .evalMap(f)
    .compile.lastOrError
    .attempt
    // An IO timeout cannot guard this test, as it would wait for an uncancelable finalizer it is meant to detect.
    .unsafeRunTimed(5.seconds)
    .getOrElse(Left(new Throwable("IMAP client hung")))
  }

  property("short-command.fails.when.server.stalls") = protect {
    run(List(greeting), readTimeout = 300.millis)(_.select(inbox)) match {
      case Left(_: InterruptedByTimeoutException) => proved
      case other => falsified :| s"Expected read timeout, got $other"
    }
  }

  property("fetch.fails.when.server.stalls.mid.response") = protect {
    run(List(greeting, partialFetch), readTimeout = 300.millis)(_.emailHeaders(headersRange)) match {
      case Left(_: InterruptedByTimeoutException) => proved
      case other => falsified :| s"Expected read timeout, got $other"
    }
  }

  // The read timeout is far longer than the test may take, so the interruption must not wait for the rest of the response.
  property("interrupted.fetch.completes.when.server.stalls.mid.response") = protect {
    run(List(greeting, partialFetch), readTimeout = 1.hour)(_.emailHeaders(headersRange).timeout(100.millis)) match {
      case Left(_: TimeoutException) => proved
      case other => falsified :| s"Expected caller timeout, got $other"
    }
  }

  property("command.after.interrupted.fetch.fails") = protect {
    run(List(greeting, partialFetch), readTimeout = 1.hour) { client =>
      client.emailHeaders(headersRange).timeout(100.millis).attempt >> client.select(inbox)
    } match {
      case Right(Left(IMAPClient.impl.UnusableConnection)) => proved
      case other => falsified :| s"Expected unusable connection, got $other"
    }
  }

  property("command.after.read.timeout.fails") = protect {
    run(List(greeting), readTimeout = 300.millis) { client =>
      client.select(inbox).attempt >> client.select(inbox)
    } match {
      case Right(Left(IMAPClient.impl.UnusableConnection)) => proved
      case other => falsified :| s"Expected unusable connection, got $other"
    }
  }

  // Sending happens while the request lock is held, a failed send must still release it.
  property("command.after.failed.send.fails") = protect {
    run(List(greeting), readTimeout = 1.hour, failWrites = true) { client =>
      client.select(inbox).attempt >> client.select(inbox)
    } match {
      case Right(Left(IMAPClient.impl.UnusableConnection)) => proved
      case other => falsified :| s"Expected unusable connection, got $other"
    }
  }

}
