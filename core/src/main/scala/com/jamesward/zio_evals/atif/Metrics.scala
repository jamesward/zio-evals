package com.jamesward.zio_evals.atif

import zio.schema.{ derived, DeriveSchema, Schema }
import zio.schema.annotation.{ fieldName, rejectExtraFields }
import AtifJson.given

// ATIF's inclusive token accounting: input tokens include both cache counts,
// output tokens include reasoning tokens, and a cache or reasoning count needs
// the total it's part of.
private object InclusiveTokens:
  def check(
      input: Option[Tokens],
      output: Option[Tokens],
      cacheRead: Option[Tokens],
      cacheWrite: Option[Tokens],
      reasoning: Option[Tokens],
  ): Either[String, Unit] =
    val cached = cacheRead.fold(0L)(_.value) + cacheWrite.fold(0L)(_.value)
    if (cacheRead.isDefined || cacheWrite.isDefined) && input.isEmpty then
      Left("cache token counts need the input token count")
    else if input.exists(_.value < cached) then
      Left(s"input tokens (${input.fold(0L)(_.value)}) must include the cache tokens ($cached)")
    else if reasoning.isDefined && output.isEmpty then Left("a reasoning token count needs the output token count")
    else if output.zip(reasoning).exists((o, r) => o.value < r.value) then
      Left("output tokens must include the reasoning tokens")
    else Right(())

@rejectExtraFields
final case class GranularTokenUsage(
    @fieldName("model_name") modelName: Option[String] = None,
    modality: Option[Modality] = None,
    @fieldName("input_tokens") inputTokens: Option[Tokens] = None,
    @fieldName("output_tokens") outputTokens: Option[Tokens] = None,
    @fieldName("cache_read_tokens") cacheReadTokens: Option[Tokens] = None,
    @fieldName("cache_write_tokens") cacheWriteTokens: Option[Tokens] = None,
    @fieldName("reasoning_tokens") reasoningTokens: Option[Tokens] = None,
    @fieldName("cost_usd") costUsd: Option[Usd] = None,
) derives CanEqual

object GranularTokenUsage:
  given Schema[GranularTokenUsage] = DeriveSchema.gen[GranularTokenUsage].transformOrFail(
    g => InclusiveTokens.check(g.inputTokens, g.outputTokens, g.cacheReadTokens, g.cacheWriteTokens, g.reasoningTokens).map(_ => g),
    Right(_),
  )

// What one LLM call (a step, or an action's own call) used.
@rejectExtraFields
final case class StepMetrics(
    @fieldName("input_tokens") inputTokens: Option[Tokens] = None,
    @fieldName("output_tokens") outputTokens: Option[Tokens] = None,
    @fieldName("cache_read_tokens") cacheReadTokens: Option[Tokens] = None,
    @fieldName("cache_write_tokens") cacheWriteTokens: Option[Tokens] = None,
    @fieldName("reasoning_tokens") reasoningTokens: Option[Tokens] = None,
    @fieldName("cost_usd") costUsd: Option[Usd] = None,
    @fieldName("cost_source") costSource: Option[CostSource] = None,
    @fieldName("retry_count") retryCount: Option[Count] = None,
    @fieldName("time_to_first_token_ms") timeToFirstTokenMs: Option[Millis] = None,
    @fieldName("duration_ms") durationMs: Option[Millis] = None,
    @fieldName("response_id") responseId: Option[String] = None,
    @fieldName("prompt_token_ids") promptTokenIds: List[Long] = Nil,
    @fieldName("completion_token_ids") completionTokenIds: List[Long] = Nil,
    logprobs: List[Double] = Nil,
    granular: List[GranularTokenUsage] = Nil,
    extensions: Option[Extensions] = None,
) derives CanEqual

object StepMetrics:
  given Schema[StepMetrics] = DeriveSchema.gen[StepMetrics].transformOrFail(
    m => InclusiveTokens.check(m.inputTokens, m.outputTokens, m.cacheReadTokens, m.cacheWriteTokens, m.reasoningTokens).map(_ => m),
    Right(_),
  )

// A rollup over a trajectory's (or a session's) steps.
@rejectExtraFields
final case class FinalMetrics(
    @fieldName("total_input_tokens") totalInputTokens: Option[Tokens] = None,
    @fieldName("total_output_tokens") totalOutputTokens: Option[Tokens] = None,
    @fieldName("total_cache_read_tokens") totalCacheReadTokens: Option[Tokens] = None,
    @fieldName("total_cache_write_tokens") totalCacheWriteTokens: Option[Tokens] = None,
    @fieldName("total_reasoning_tokens") totalReasoningTokens: Option[Tokens] = None,
    @fieldName("total_cost_usd") totalCostUsd: Option[Usd] = None,
    @fieldName("cost_source") costSource: Option[CostSource] = None,
    @fieldName("total_steps") totalSteps: Option[Count] = None,
    @fieldName("total_llm_calls") totalLlmCalls: Option[Count] = None,
    @fieldName("total_duration_ms") totalDurationMs: Option[Millis] = None,
    granular: List[GranularTokenUsage] = Nil,
    extensions: Option[Extensions] = None,
) derives CanEqual

object FinalMetrics:
  given Schema[FinalMetrics] = DeriveSchema.gen[FinalMetrics].transformOrFail(
    m =>
      InclusiveTokens.check(m.totalInputTokens, m.totalOutputTokens, m.totalCacheReadTokens, m.totalCacheWriteTokens,
        m.totalReasoningTokens).map(_ => m),
    Right(_),
  )
