import { parseEstimate } from './parse-estimate';

const eggs = { food_name: 'Eggs on toast', calories: 270, protein_g: 16, carbs_g: 20, fat_g: 13 };
const json = JSON.stringify(eggs);

test.each([
  ['plain', json],
  ['fenced', '```json\n' + JSON.stringify(eggs, null, 2) + '\n```'],
  ['surrounded by prose', `Here you go [estimate]:\n${json}\nEnjoy {your} meal!`],
  ['after a discarded draft', `${JSON.stringify({ ...eggs, calories: 999 })} Correction: ${json}`],
])('reads JSON that is %s', (_, text) => {
  expect(parseEstimate(text)).toEqual({ ok: true, estimate: eggs });
});

test('ignores brackets and quotes inside strings', () => {
  const name = 'Taco } "large" {';
  const result = parseEstimate(`x ${JSON.stringify({ ...eggs, food_name: name })}`);
  expect(result).toMatchObject({ ok: true, estimate: { food_name: name } });
});

test('accepts numbers written as text', () => {
  const text = JSON.stringify({ ...eggs, calories: '1,250 kcal', protein_g: '~16.25 g' });
  expect(parseEstimate(text)).toMatchObject({ estimate: { calories: 1250, protein_g: 16.3 } });
});

test('adds up a list of foods instead of keeping only one', () => {
  expect(parseEstimate(JSON.stringify([eggs, eggs]))).toMatchObject({
    estimate: { food_name: 'Eggs on toast, Eggs on toast', calories: 540, fat_g: 26 },
  });
});

test.each([
  ['no JSON', 'About 300 calories.'],
  ['empty', ''],
  ['truncated', json.slice(0, 40)],
  ['missing a value', JSON.stringify({ ...eggs, fat_g: undefined })],
  ['a range', JSON.stringify({ ...eggs, calories: '200-300' })],
  ['negative', JSON.stringify({ ...eggs, calories: -5 })],
])('rejects an answer that is %s', (_, text) => {
  expect(parseEstimate(text)).toEqual({ ok: false, reason: 'invalid' });
});

test('passes on the reason when there is no food', () => {
  expect(parseEstimate('{"error": "This is a photo of a cat."}')).toEqual({
    ok: false,
    reason: 'no_food',
    message: 'This is a photo of a cat.',
  });
});
