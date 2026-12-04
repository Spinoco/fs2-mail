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
    * All writes succeed immediately.
    */
  def stallingSocket(responses: List[String]): IO[Socket[IO]] = {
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
        def write(bytes: Chunk[Byte]): IO[Unit] = IO.unit
        def writes: Pipe[IO, Byte, Nothing] = _.chunks.foreach(write)
      }
    }
  }

  val greeting = "* OK IMAP ready\r\n"

  // Fetch response that announces 100 bytes of header but delivers only part of them.
  val partialFetch = "* 1 FETCH (UID 5 BODY[HEADER] {100}\r\nSubject: partial\r\n"

  val headersRange: NumericRange[Long] = NumericRange(5L, 5L, 1L)

  // Compile-only: the timeouts have defaults and follow the original parameters, so existing calls still compile.
  def sourceCompatible(socket: Socket[IO]): List[Stream[IO, IMAPClient[IO]]] = List(
    IMAPClient.mk[IO](socket)
    , IMAPClient.mk[IO](socket, 32 * 1024, 64)
  )

  def run[A](responses: List[String])(f: IMAPClient[IO] => IO[A]): Either[Throwable, A] = {
    Stream.eval(stallingSocket(responses))
    .flatMap(IMAPClient.mk[IO](_, sendTimeout = 1.second, readTimeout = 300.millis))
    .evalMap(f)
    .compile.lastOrError
    .attempt
    // An IO timeout cannot guard this test, as it would wait for the uncancelable drain it is meant to detect.
    .unsafeRunTimed(10.seconds)
    .getOrElse(Left(new Throwable("IMAP client hung")))
  }

  property("short-command.fails.when.server.stalls") = protect {
    run(List(greeting))(_.select(tag[MailboxName]("INBOX"))) match {
      case Left(_: InterruptedByTimeoutException) => proved
      case other => falsified :| s"Expected read timeout, got $other"
    }
  }

  property("fetch.fails.when.server.stalls.mid.response") = protect {
    run(List(greeting, partialFetch))(_.emailHeaders(headersRange)) match {
      case Left(_: InterruptedByTimeoutException) => proved
      case other => falsified :| s"Expected read timeout, got $other"
    }
  }

  // The caller gives up before the read timeout. The rest of the response is drained in an uncancelable finalizer,
  // so the interruption completes only once the read timeout ends the drain.
  property("interrupted.fetch.completes.when.server.stalls.mid.response") = protect {
    run(List(greeting, partialFetch))(_.emailHeaders(headersRange).timeout(100.millis)) match {
      case Left(_: TimeoutException) => proved
      case other => falsified :| s"Expected caller timeout, got $other"
    }
  }

}
