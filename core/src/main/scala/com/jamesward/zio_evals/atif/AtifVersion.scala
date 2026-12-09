package com.jamesward.zio_evals.atif

import zio.schema.Schema

// The ATIF `schema_version` values this library reads and writes. The model is
// the newest version's; a later version is added as a new case (plus its fields
// on the model), and `Current` moves to it.
enum AtifVersion(val wire: String) derives CanEqual:
  case V1_8 extends AtifVersion("ATIF-v1.8")

object AtifVersion:
  val Current: AtifVersion = V1_8

  def parse(wire: String): Either[String, AtifVersion] =
    values.find(_.wire == wire).toRight(
      s"unsupported ATIF schema_version '$wire' (supported: ${values.map(_.wire).mkString(", ")})"
    )

  given Schema[AtifVersion] = Schema[String].transformOrFail(parse, v => Right(v.wire))
