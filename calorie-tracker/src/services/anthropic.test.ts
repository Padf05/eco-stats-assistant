import { estimateMeal, SYSTEM_PROMPT } from './anthropic';

const eggs = { food_name: 'Eggs', calories: 140, protein_g: 12, carbs_g: 1, fat_g: 10 };
const base = { apiKey: 'sk-ant-test', model: 'claude-opus-5-6' as const, description: ' 2 eggs ' };
const fetchMock = jest.fn();
const realFetch = globalThis.fetch;

function reply(status: number, body: unknown, headers: Record<string, string> = {}) {
  return {
    ok: status < 400,
    status,
    headers: { get: (name: string) => headers[name] ?? null },
    json: async () => body,
  };
}
const answer = (text: string, stop_reason = 'end_turn') =>
  reply(200, {
    stop_reason,
    content: [
      { type: 'thinking', thinking: '', signature: 'x' },
      { type: 'text', text },
    ],
  });
const failure = (promise: Promise<unknown>) =>
  promise.then(
    () => {
      throw new Error('expected a rejection');
    },
    (error) => error,
  );

beforeEach(() => {
  jest.useFakeTimers();
  fetchMock.mockReset();
  globalThis.fetch = fetchMock as unknown as typeof fetch;
});
afterEach(() => {
  jest.useRealTimers();
  globalThis.fetch = realFetch;
});

test('sends the documented request and skips thinking blocks in the reply', async () => {
  fetchMock.mockResolvedValue(answer(JSON.stringify(eggs)));
  await expect(estimateMeal(base)).resolves.toEqual(eggs);

  const [url, init] = fetchMock.mock.calls[0];
  expect(url).toBe('https://api.anthropic.com/v1/messages');
  expect(init.method).toBe('POST');
  expect(init.headers).toEqual({
    Authorization: 'Bearer sk-ant-test',
    'anthropic-version': '2026-10-21',
    'content-type': 'application/json',
  });
  // Exact match: also proves temperature, top_p, top_k and thinking are never sent.
  expect(JSON.parse(init.body)).toEqual({
    model: 'claude-opus-5-6',
    max_tokens: 16000,
    system: SYSTEM_PROMPT,
    messages: [{ role: 'user', content: [{ type: 'text', text: '2 eggs' }] }],
  });
});

test('sends a photo as a base64 image block', async () => {
  fetchMock.mockResolvedValue(answer(JSON.stringify(eggs)));
  await estimateMeal({ ...base, description: '', image: { base64: 'QUJD', mediaType: 'image/jpeg' } });
  const { content } = JSON.parse(fetchMock.mock.calls[0][1].body).messages[0];
  expect(content[0]).toEqual({
    type: 'image',
    source: { type: 'base64', media_type: 'image/jpeg', data: 'QUJD' },
  });
  expect(content[1].text).not.toBe('');
});

test.each([
  [400, 'request'],
  [401, 'auth'],
  [402, 'billing'],
  [404, 'request'],
  [429, 'rate_limit'],
])('HTTP %i is reported as %s without retrying', async (status, kind) => {
  fetchMock.mockResolvedValue(reply(status, { error: { message: 'details' } }));
  expect(await failure(estimateMeal(base))).toMatchObject({ name: 'EstimateError', kind });
  expect(fetchMock).toHaveBeenCalledTimes(1);
});

test('retries when overloaded, then succeeds', async () => {
  fetchMock.mockResolvedValueOnce(reply(529, {})).mockResolvedValueOnce(answer(JSON.stringify(eggs)));
  const result = estimateMeal(base);
  await jest.advanceTimersByTimeAsync(1_000);
  await expect(result).resolves.toEqual(eggs);
});

test('gives up after repeated server errors', async () => {
  fetchMock.mockResolvedValue(reply(503, null));
  const error = failure(estimateMeal(base));
  await jest.advanceTimersByTimeAsync(5_000);
  expect(await error).toMatchObject({ kind: 'overloaded' });
  expect(fetchMock).toHaveBeenCalledTimes(3);
});

test('explains refusals, cut-off and unreadable answers, and photos without food', async () => {
  fetchMock.mockResolvedValueOnce(reply(200, { stop_reason: 'refusal', content: [] }));
  expect(await failure(estimateMeal(base))).toMatchObject({ kind: 'refusal' });
  fetchMock.mockResolvedValueOnce(answer('{"food_name": "Eg', 'max_tokens'));
  expect((await failure(estimateMeal(base))).message).toMatch(/cut off/);
  fetchMock.mockResolvedValueOnce(answer('No idea'));
  expect(await failure(estimateMeal(base))).toMatchObject({ kind: 'bad_response' });
  fetchMock.mockResolvedValueOnce(answer('{"error": "A cat."}'));
  expect(await failure(estimateMeal(base))).toMatchObject({ kind: 'no_food', message: 'A cat.' });
});

test('reports a lost connection', async () => {
  fetchMock.mockRejectedValue(new TypeError('Network request failed'));
  expect(await failure(estimateMeal(base))).toMatchObject({ kind: 'network' });
});

describe('while waiting for a reply', () => {
  beforeEach(() => {
    fetchMock.mockImplementation(
      (_url, { signal }) =>
        new Promise((_resolve, reject) =>
          signal.addEventListener('abort', () => reject(new Error('Aborted'))),
        ),
    );
  });

  test('can be cancelled', async () => {
    const controller = new AbortController();
    const error = failure(estimateMeal({ ...base, signal: controller.signal }));
    controller.abort();
    expect(await error).toMatchObject({ kind: 'cancelled' });
  });

  test('times out', async () => {
    const error = failure(estimateMeal(base));
    await jest.advanceTimersByTimeAsync(120_000);
    expect(await error).toMatchObject({ kind: 'timeout' });
  });
});
