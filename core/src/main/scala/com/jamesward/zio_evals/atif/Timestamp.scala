package com.jamesward.zio_evals.atif

import java.time.{ Instant, LocalDateTime, ZoneOffset }
import java.time.format.DateTimeFormatter
import zio.schema.Schema

// An RFC 3339 timestamp with an explicit offset, kept as written. Readers
// accept any offset and a fraction of any length; writers emit UTC (`Z`).
opaque type Timestamp = String

object Timestamp:
  // RFC 3339 §5.6 date-time: `T` and `Z` may be lower case, seconds may be 60 (a leap second).
  private val Rfc3339 =
    """(\d{4})-(\d{2})-(\d{2})[Tt](\d{2}):(\d{2}):(\d{2})(\.\d+)?([Zz]|[+-](\d{2}):(\d{2}))""".r

  def apply(instant: Instant): Timestamp = DateTimeFormatter.ISO_INSTANT.format(instant)

  def parse(value: String): Either[String, Timestamp] =
    val valid = value match
      case Rfc3339(y, mo, d, h, mi, s, _, _, oh, om) =>
        val month = mo.toInt
        1 <= month && month <= 12 && 1 <= d.toInt && d.toInt <= daysIn(y.toInt, month) && h.toInt <= 23 &&
        mi.toInt <= 59 && s.toInt <= 60 && Option(oh).forall(_.toInt <= 23) && Option(om).forall(_.toInt <= 59)
      case _ => false
    Either.cond(valid, value, s"'$value' is not an RFC 3339 timestamp")

  private def daysIn(year: Int, month: Int): Int = month match
    case 2 => if (year % 4 == 0 && year % 100 != 0) || year % 400 == 0 then 29 else 28
    case 4 | 6 | 9 | 11 => 30
    case _ => 31

  extension (t: Timestamp)
    def value: String = t
    // A leap second (`:60`) is read as the second before the next minute. RFC 3339 allows
    // offsets up to ±23:59 and any number of fraction digits, more than `OffsetDateTime` reads.
    def toInstant: Instant = t match
      case Rfc3339(y, mo, d, h, mi, s, fraction, offset, oh, om) =>
        val local = LocalDateTime.of(y.toInt, mo.toInt, d.toInt, h.toInt, mi.toInt, s.toInt.min(59))
        val nanos = Option(fraction).fold(0)(f => (f.drop(1) + "000000000").take(9).toInt)
        val offsetSeconds = Option(oh).fold(0) { hours =>
          val seconds = hours.toInt * 3600 + om.toInt * 60
          if offset.startsWith("-") then -seconds else seconds
        }
        Instant.ofEpochSecond(local.toEpochSecond(ZoneOffset.UTC) - offsetSeconds, nanos.toLong)
      case _ => throw IllegalStateException(s"a Timestamp that isn't RFC 3339: $t")

  given Schema[Timestamp]                 = Schema[String].transformOrFail(parse, t => Right(t))
  given CanEqual[Timestamp, Timestamp]    = CanEqual.derived
  given Ordering[Timestamp]               = Ordering.by(_.toInstant)

// A content digest: `urn:sha256:` and 64 lower-case hex digits.
opaque type Sha256Urn = String

object Sha256Urn:
  private val Pattern = "urn:sha256:[0-9a-f]{64}".r

  def from(value: String): Either[String, Sha256Urn] =
    Either.cond(Pattern.matches(value), value, s"'$value' is not urn:sha256:<64 lower-case hex digits>")

  def of(bytes: Array[Byte]): Sha256Urn =
    "urn:sha256:" + java.security.MessageDigest.getInstance("SHA-256").digest(bytes).map(b => f"$b%02x").mkString

  extension (urn: Sha256Urn) def value: String = urn

  given Schema[Sha256Urn]              = Schema[String].transformOrFail(from, urn => Right(urn))
  given CanEqual[Sha256Urn, Sha256Urn] = CanEqual.derived
