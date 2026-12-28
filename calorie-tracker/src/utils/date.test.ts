import { addDays, formatDay, monthGrid, toDayKey } from './date';

test('uses the local calendar day, even late at night', () => {
  expect(toDayKey(new Date(2026, 0, 5, 23, 59))).toBe('2026-01-05');
});

test('moves across months, years, leap days and every day of a year', () => {
  expect(addDays('2026-01-01', -1)).toBe('2025-12-31');
  expect(addDays('2028-02-28', 1)).toBe('2028-02-29');
  let day = '2026-01-01';
  for (let i = 0; i < 365; i++) day = addDays(day, 1);
  expect(day).toBe('2027-01-01');
});

test('names nearby days', () => {
  expect(formatDay('2026-03-02', '2026-03-02')).toBe('Today');
  expect(formatDay('2026-02-28', '2026-03-01')).toBe('Yesterday');
});

test('month grid starts on Monday and holds every day', () => {
  const weeks = monthGrid(2026, 1);
  expect(weeks[0]).toEqual([null, null, null, null, null, null, '2026-02-01']);
  expect(weeks.flat().filter(Boolean)).toHaveLength(28);
  expect(weeks.every((week) => week.length === 7)).toBe(true);
});
