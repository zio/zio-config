package zio.config.magnolia

import zio.Config

import java.util.UUID
import scala.util.Try

/**
 * Decodes a map key from its text, for the `DeriveConfig` instance of `Map[K, V]`. ZIO Config provides instances for
 * `String`, `UUID`, `Int` and `Long`. For another key type, put an instance in implicit scope.
 *
 * {{{
 * import zio._
 * import zio.config.magnolia._
 *
 * final case class EntryId(value: String)
 *
 * object EntryId {
 *   implicit val keyDecoder: ConfigKeyDecoder[EntryId] = (key: String) => Right(EntryId(key))
 * }
 *
 * final case class Limits(perEntry: Map[EntryId, Int])
 *
 * val limits: IO[Config.Error, Limits] =
 *   ConfigProvider.fromMap(Map("perEntry.a" -> "1", "perEntry.b" -> "2")).load(deriveConfig[Limits])
 * // succeeds with Limits(Map(EntryId(a) -> 1, EntryId(b) -> 2))
 * }}}
 */
trait ConfigKeyDecoder[A] {

  /** Returns the key as an `A`, or a `Config.Error` when the text isn't a valid key. */
  def decode(key: String): Either[Config.Error, A]
}

/** Instances of `ConfigKeyDecoder` for `String`, `UUID`, `Int` and `Long`. */
object ConfigKeyDecoder {

  /** Returns the `ConfigKeyDecoder[A]` that implicit search finds. */
  def apply[A](implicit ev: ConfigKeyDecoder[A]): ConfigKeyDecoder[A] = ev

  /** Keeps the key as it is. */
  implicit val string: ConfigKeyDecoder[String] = (key: String) => Right(key)

  /** Decodes a key in the standard `UUID` text form, such as `123e4567-e89b-12d3-a456-426614174000`. */
  implicit val uuid: ConfigKeyDecoder[UUID] = (key: String) =>
    Try(UUID.fromString(key)).toEither.left
      .map(_ => Config.Error.InvalidData(message = s"Expected a UUID but found: $key"))

  /** Decodes a key written in decimal, such as `42`, as an `Int`. A value out of range fails. */
  implicit val int: ConfigKeyDecoder[Int] = (key: String) =>
    Try(key.toInt).toEither.left
      .map(_ => Config.Error.InvalidData(message = s"Expected an Int but found: $key"))

  /** Decodes a key written in decimal as a `Long`. A value out of range fails. */
  implicit val long: ConfigKeyDecoder[Long] = (key: String) =>
    Try(key.toLong).toEither.left
      .map(_ => Config.Error.InvalidData(message = s"Expected a Long but found: $key"))
}
