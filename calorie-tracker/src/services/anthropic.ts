import type { ModelId } from './models';
import { parseEstimate, type Estimate } from './parse-estimate';

const API_URL = 'https://api.anthropic.com/v1/messages';
const API_VERSION = '2026-10-21';
const TIMEOUT_MS = 120_000;
/** Waits before retrying when Anthropic is briefly overloaded or failing. */
const RETRY_DELAYS_MS = [1_000, 3_000];

// Thinking counts towards this limit, so it is far above what the JSON needs. Only used tokens are billed.
const MAX_TOKENS = 16_000;

export const SYSTEM_PROMPT = `You are a nutrition estimator inside a personal calorie-tracking app. The user describes a meal, sends a photo of it, or both.

Respond with a single JSON object and nothing else: no markdown, no code fences, no commentary. Use exactly these keys:
{"food_name": string, "calories": number, "protein_g": number, "carbs_g": number, "fat_g": number}

- food_name: a short name for the meal, in the language the user wrote in (English if there is only a photo).
- calories: kilocalories for everything described or shown. protein_g, carbs_g and fat_g are grams.
- All values are plain non-negative numbers, without units or ranges. Give your single best estimate.
- When there are several foods, combine them into one total.
- When the amount isn't stated, assume a typical portion; in a photo, judge it from the plate, cutlery and surroundings. Include likely cooking oil, dressings and sauces.
- When both text and a photo are given, trust the text for ingredients and amounts.

If there is no food or drink to estimate, respond with {"error": "<short reason>"} instead.`;

export type MealImage = { base64: string; mediaType: 'image/jpeg' };

export type EstimateRequest = {
  apiKey: string;
  model: ModelId;
  description?: string;
  image?: MealImage;
  signal?: AbortSignal;
};

export type EstimateErrorKind =
  | 'cancelled'
  | 'timeout'
  | 'network'
  | 'auth'
  | 'billing'
  | 'rate_limit'
  | 'overloaded'
  | 'request'
  | 'refusal'
  | 'no_food'
  | 'bad_response';

export class EstimateError extends Error {
  constructor(
    readonly kind: EstimateErrorKind,
    message: string,
  ) {
    super(message);
    this.name = 'EstimateError';
  }
}

type ContentBlock = { type: string; text?: string };
type MessagesResponse = { content?: ContentBlock[]; stop_reason?: string };

export function buildRequestBody({ model, description, image }: Omit<EstimateRequest, 'apiKey'>) {
  const text = description?.trim();
  return {
    model,
    max_tokens: MAX_TOKENS,
    system: SYSTEM_PROMPT,
    messages: [
      {
        role: 'user',
        content: [
          ...(image
            ? [
                {
                  type: 'image',
                  source: { type: 'base64', media_type: image.mediaType, data: image.base64 },
                },
              ]
            : []),
          { type: 'text', text: text || 'Estimate the nutrition of the meal in this photo.' },
        ],
      },
    ],
  };
}

async function httpError(response: Response): Promise<EstimateError> {
  const body = (await response.json().catch(() => null)) as {
    error?: { message?: string };
  } | null;
  const detail = body?.error?.message;
  switch (response.status) {
    case 401:
      return new EstimateError('auth', 'Anthropic rejected your API key. Check it in Settings.');
    case 402:
      return new EstimateError('billing', 'There is a billing problem on your Anthropic account.');
    case 403:
      return new EstimateError('auth', detail ?? "Your API key isn't allowed to do this.");
    case 404:
      return new EstimateError(
        'request',
        "Your account can't use this model. Pick another one in Settings.",
      );
    case 413:
      return new EstimateError('request', 'The photo is too large to send.');
    case 429: {
      const wait = Number(response.headers.get('retry-after'));
      return new EstimateError(
        'rate_limit',
        wait > 0
          ? `Rate or spending limit reached. Try again in ${Math.ceil(wait)} seconds.`
          : (detail ?? 'Rate or spending limit reached. Try again shortly.'),
      );
    }
  }
  if (response.status >= 500) {
    return new EstimateError('overloaded', 'Anthropic is having trouble right now. Try again shortly.');
  }
  // A 400 also covers "credit balance is too low", so the API's own explanation is the useful one.
  return new EstimateError('request', detail ?? `The request failed (HTTP ${response.status}).`);
}

function readEstimate(message: MessagesResponse): Estimate {
  if (message.stop_reason === 'refusal') {
    throw new EstimateError('refusal', 'Claude declined to answer this one. Try rewording it.');
  }
  // Thinking blocks come first in `content`; only text blocks hold the answer.
  const text = (Array.isArray(message.content) ? message.content : [])
    .filter((block) => block.type === 'text' && typeof block.text === 'string')
    .map((block) => block.text)
    .join('\n');
  const result = parseEstimate(text);
  if (result.ok) return result.estimate;
  if (result.reason === 'no_food') {
    throw new EstimateError('no_food', result.message || 'No food was found to estimate.');
  }
  throw new EstimateError(
    'bad_response',
    message.stop_reason === 'max_tokens'
      ? "Claude's answer was cut off. Try again, or describe the meal more simply."
      : "Claude's answer couldn't be read. Try again, or enter the meal manually.",
  );
}

function pause(ms: number, signal: AbortSignal): Promise<void> {
  return new Promise((resolve) => {
    const timer = setTimeout(done, ms);
    function done() {
      clearTimeout(timer);
      signal.removeEventListener('abort', done);
      resolve();
    }
    signal.addEventListener('abort', done);
  });
}

/** Asks Claude for a meal's nutrition. Always rejects with an EstimateError that is safe to show. */
export async function estimateMeal(request: EstimateRequest): Promise<Estimate> {
  const controller = new AbortController();
  let timedOut = false;
  const timer = setTimeout(() => {
    timedOut = true;
    controller.abort();
  }, TIMEOUT_MS);
  const cancel = () => controller.abort();
  if (request.signal?.aborted) cancel();
  request.signal?.addEventListener('abort', cancel);

  const throwIfAborted = () => {
    if (!controller.signal.aborted) return;
    throw timedOut
      ? new EstimateError('timeout', 'Claude took too long to answer. Try again.')
      : new EstimateError('cancelled', 'Cancelled.');
  };

  try {
    const body = JSON.stringify(buildRequestBody(request));
    for (let attempt = 0; ; attempt++) {
      throwIfAborted();
      const response = await fetch(API_URL, {
        method: 'POST',
        headers: {
          Authorization: `Bearer ${request.apiKey}`,
          'anthropic-version': API_VERSION,
          'content-type': 'application/json',
        },
        body,
        signal: controller.signal,
      });
      if (response.ok) return readEstimate((await response.json()) as MessagesResponse);
      if (response.status < 500 || attempt >= RETRY_DELAYS_MS.length) throw await httpError(response);
      await pause(RETRY_DELAYS_MS[attempt], controller.signal);
    }
  } catch (error) {
    if (error instanceof EstimateError) throw error;
    throwIfAborted();
    if (error instanceof SyntaxError) {
      throw new EstimateError('bad_response', "Anthropic's reply couldn't be read. Try again.");
    }
    throw new EstimateError('network', "Couldn't reach Anthropic. Check your internet connection.");
  } finally {
    clearTimeout(timer);
    request.signal?.removeEventListener('abort', cancel);
  }
}
