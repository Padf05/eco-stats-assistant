import { DatabaseSync } from 'node:sqlite';

import {
  addMeal,
  DEFAULT_GOALS,
  deleteMeal,
  getGoals,
  getHistory,
  getMeal,
  getMealsForDay,
  getSetting,
  migrate,
  saveGoals,
  setSetting,
  updateMeal,
  type Db,
  type MealInput,
} from '.';

/** Runs the app's real SQL on Node's built-in SQLite. */
function openTestDb(): Db {
  const sqlite = new DatabaseSync(':memory:');
  return {
    execAsync: async (sql: string) => sqlite.exec(sql),
    runAsync: async (sql: string, params: (string | number)[] = []) => {
      const result = sqlite.prepare(sql).run(...params);
      return { changes: Number(result.changes), lastInsertRowId: Number(result.lastInsertRowid) };
    },
    getFirstAsync: async (sql: string, params: (string | number)[] = []) =>
      sqlite.prepare(sql).get(...params) ?? null,
    getAllAsync: async (sql: string, params: (string | number)[] = []) =>
      sqlite.prepare(sql).all(...params),
  } as unknown as Db;
}

const toast: MealInput = {
  day: '2026-05-01',
  food_name: "Mum's toast",
  servings: 2,
  calories: 100,
  protein_g: 4,
  carbs_g: 18,
  fat_g: 1.5,
  source: 'text',
};

let db: Db;
beforeEach(async () => {
  db = openTestDb();
  await migrate(db);
});

test('migrating again keeps the data', async () => {
  await addMeal(db, toast);
  await migrate(db);
  expect(await getMealsForDay(db, toast.day)).toHaveLength(1);
});

test('adds, edits and deletes a meal', async () => {
  const id = await addMeal(db, toast, 123);
  expect(await getMeal(db, id)).toEqual({ ...toast, id, created_at: 123 });

  await updateMeal(db, id, { ...toast, food_name: 'Toast', servings: 0.5 });
  expect(await getMeal(db, id)).toMatchObject({ food_name: 'Toast', servings: 0.5, day: toast.day });

  await deleteMeal(db, id);
  expect(await getMeal(db, id)).toBeNull();
});

test('lists only the meals of the requested day, in order', async () => {
  await addMeal(db, { ...toast, food_name: 'Lunch' }, 2);
  await addMeal(db, { ...toast, food_name: 'Breakfast' }, 1);
  await addMeal(db, { ...toast, day: '2026-05-02' }, 3);
  const names = (await getMealsForDay(db, '2026-05-01')).map((meal) => meal.food_name);
  expect(names).toEqual(['Breakfast', 'Lunch']);
});

test('past days keep the targets they had', async () => {
  expect(await getGoals(db, '2026-05-01')).toEqual(DEFAULT_GOALS);
  const withCalories = (calories: number) => ({ ...DEFAULT_GOALS, calories });
  await saveGoals(db, '2026-05-01', withCalories(1800));
  await saveGoals(db, '2026-05-10', withCalories(2500));
  await saveGoals(db, '2026-05-10', withCalories(2400));
  expect((await getGoals(db, '2026-04-01')).calories).toBe(1800);
  expect((await getGoals(db, '2026-05-09')).calories).toBe(1800);
  expect((await getGoals(db, '2026-05-10')).calories).toBe(2400);
  expect((await getGoals(db, '2026-06-01')).calories).toBe(2400);
});

test('history totals each day by servings, newest first, against its own target', async () => {
  await saveGoals(db, '2026-05-02', { ...DEFAULT_GOALS, calories: 1500 });
  await saveGoals(db, '2026-05-03', { ...DEFAULT_GOALS, calories: 1900 });
  await addMeal(db, toast);
  await addMeal(db, { ...toast, servings: 1 });
  await addMeal(db, { ...toast, day: '2026-05-03' });
  expect(await getHistory(db)).toMatchObject([
    { day: '2026-05-03', meal_count: 1, calories: 200, goal_calories: 1900 },
    { day: '2026-05-01', meal_count: 2, calories: 300, fat_g: 4.5, goal_calories: 1500 },
  ]);
});

test('stores settings', async () => {
  expect(await getSetting(db, 'model')).toBeNull();
  await setSetting(db, 'model', 'a');
  await setSetting(db, 'model', 'b');
  expect(await getSetting(db, 'model')).toBe('b');
});
