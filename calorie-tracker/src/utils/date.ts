/** Days are stored as local-time `YYYY-MM-DD` keys, so a meal stays on the day you ate it. */
export type DayKey = string;

export function toDayKey(date: Date): DayKey {
  const month = String(date.getMonth() + 1).padStart(2, '0');
  const day = String(date.getDate()).padStart(2, '0');
  return `${date.getFullYear()}-${month}-${day}`;
}

export function fromDayKey(key: DayKey): Date {
  const [year, month, day] = key.split('-').map(Number);
  return new Date(year, month - 1, day);
}

export function today(): DayKey {
  return toDayKey(new Date());
}

/** Calendar arithmetic rather than adding 24h, which breaks on daylight-saving changes. */
export function addDays(key: DayKey, days: number): DayKey {
  const date = fromDayKey(key);
  return toDayKey(new Date(date.getFullYear(), date.getMonth(), date.getDate() + days));
}

export function formatDay(key: DayKey, now: DayKey = today()): string {
  if (key === now) return 'Today';
  if (key === addDays(now, -1)) return 'Yesterday';
  const date = fromDayKey(key);
  return date.toLocaleDateString(undefined, {
    weekday: 'short',
    day: 'numeric',
    month: 'short',
    ...(key.slice(0, 4) === now.slice(0, 4) ? {} : { year: 'numeric' }),
  });
}

/** Weeks (Monday first) covering a month; cells outside the month are null. */
export function monthGrid(year: number, monthIndex: number): (DayKey | null)[][] {
  const lead = (new Date(year, monthIndex, 1).getDay() + 6) % 7;
  const count = new Date(year, monthIndex + 1, 0).getDate();
  const cells: (DayKey | null)[] = Array(lead).fill(null);
  for (let day = 1; day <= count; day++) cells.push(toDayKey(new Date(year, monthIndex, day)));
  while (cells.length % 7 !== 0) cells.push(null);
  return Array.from({ length: cells.length / 7 }, (_, i) => cells.slice(i * 7, i * 7 + 7));
}
