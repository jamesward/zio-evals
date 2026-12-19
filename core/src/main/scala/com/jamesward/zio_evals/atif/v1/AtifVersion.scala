package com.jamesward.zio_evals.atif.v1

import zio.schema.Schema

// The ATIF v1 `schema_version` values this library reads. Every version is
// read with v1.8's model (a superset of the earlier ones), to be upgraded to v2.
enum AtifVersion(val wire: String) derives CanEqual:
  case V1_0 extends AtifVersion("ATIF-v1.0")
  case V1_1 extends AtifVersion("ATIF-v1.1")
  case V1_2 extends AtifVersion("ATIF-v1.2")
  case V1_3 extends AtifVersion("ATIF-v1.3")
  case V1_4 extends AtifVersion("ATIF-v1.4")
  case V1_5 extends AtifVersion("ATIF-v1.5")
  case V1_6 extends AtifVersion("ATIF-v1.6")
  case V1_7 extends AtifVersion("ATIF-v1.7")
  case V1_8 extends AtifVersion("ATIF-v1.8")

object AtifVersion:
  def parse(wire: String): Either[String, AtifVersion] =
    values.find(_.wire == wire).toRight(
      s"unsupported ATIF schema_version '$wire' (supported: ${values.map(_.wire).mkString(", ")})"
    )

  given Schema[AtifVersion] = Schema[String].transformOrFail(parse, v => Right(v.wire))
