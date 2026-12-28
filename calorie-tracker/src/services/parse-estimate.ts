import { NUTRIENTS, round1, sum, type Nutrition } from '@/utils/nutrition';

export type Estimate = Nutrition & { food_name: string };

export type ParseResult =
  | { ok: true; estimate: Estimate }
  | { ok: false; reason: 'no_food' | 'invalid'; message?: string };

/** Accepts 250, "250", "1,250 kcal", "~12.5 g". Rejects ranges, negatives and anything unclear. */
function toAmount(value: unknown): number | null {
  if (typeof value === 'number') return Number.isFinite(value) && value >= 0 ? value : null;
  if (typeof value !== 'string') return null;
  const match = /^\s*~?\s*(\d{1,3}(?:,\d{3})+|\d+)(\.\d+)?\s*(kcal|cal|calories|g|grams?)?\s*$/i.exec(value);
  return match ? Number(match[1].replace(/,/g, '') + (match[2] ?? '')) : null;
}

function toEstimate(value: unknown): Estimate | null {
  if (Array.isArray(value)) {
    // A list means one object per food: the meal is all of them together.
    const items = value.map(toEstimate);
    if (items.length === 0 || items.some((item) => item === null)) return null;
    const foods = items as Estimate[];
    return { food_name: foods.map((food) => food.food_name).join(', '), ...sum(foods) };
  }
  if (typeof value !== 'object' || value === null) return null;
  const record = value as Record<string, unknown>;
  const amounts = {} as Nutrition;
  for (const key of NUTRIENTS) {
    const amount = toAmount(record[key]);
    if (amount === null) return null;
    amounts[key] = key === 'calories' ? Math.round(amount) : round1(amount);
  }
  const name = typeof record.food_name === 'string' ? record.food_name.trim() : '';
  return { food_name: name || 'Meal', ...amounts };
}

/** Index just past the JSON value opening at `start`, or -1. Ignores brackets inside strings. */
function endOfValue(text: string, start: number): number {
  let depth = 0;
  let inString = false;
  for (let i = start; i < text.length; i++) {
    const char = text[i];
    if (inString) {
      if (char === '\\') i++;
      else if (char === '"') inString = false;
    } else if (char === '"') inString = true;
    else if (char === '{' || char === '[') depth++;
    else if (char === '}' || char === ']') {
      depth--;
      if (depth === 0) return i + 1;
    }
  }
  return -1;
}

/** Every top-level JSON object or array in the text, skipping prose and markdown fences. */
function findJson(text: string): unknown[] {
  const found: unknown[] = [];
  let i = 0;
  while (i < text.length) {
    if (text[i] === '{' || text[i] === '[') {
      const end = endOfValue(text, i);
      if (end !== -1) {
        try {
          found.push(JSON.parse(text.slice(i, end)));
          i = end;
          continue;
        } catch {
          // Not JSON (e.g. "[note]"): keep scanning from the next character.
        }
      }
    }
    i++;
  }
  return found;
}

export function parseEstimate(text: string): ParseResult {
  const values = findJson(text);
  // If the model revised itself, the last complete answer is the one it settled on.
  for (const value of values.reverse()) {
    const estimate = toEstimate(value);
    if (estimate) return { ok: true, estimate };
    const error = (value as { error?: unknown } | null)?.error;
    if (typeof error === 'string') return { ok: false, reason: 'no_food', message: error };
  }
  return { ok: false, reason: 'invalid' };
}
