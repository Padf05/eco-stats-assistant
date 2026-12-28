import type { SQLiteDatabase } from 'expo-sqlite';

import type { DayKey } from '@/utils/date';
import type { Nutrition } from '@/utils/nutrition';

/** The part of expo-sqlite used here, so tests can run the same SQL on Node's SQLite. */
export type Db = Pick<SQLiteDatabase, 'execAsync' | 'runAsync' | 'getFirstAsync' | 'getAllAsync'>;

export const DATABASE_NAME = 'calories.db';

export type MealSource = 'text' | 'photo' | 'manual';

/** Nutrition values are per serving; multiply by `servings` for what was eaten. */
export type MealInput = Nutrition & {
  day: DayKey;
  food_name: string;
  servings: number;
  source: MealSource;
};

export type Meal = MealInput & { id: number; created_at: number };

export type Goals = Nutrition;

export type DaySummary = Nutrition & { day: DayKey; meal_count: number; goal_calories: number };

export const DEFAULT_GOALS: Goals = { calories: 2000, protein_g: 120, carbs_g: 220, fat_g: 70 };

/** Append a script to change the schema; never edit one that has already run on your phone. */
const MIGRATIONS = [
  `
  CREATE TABLE meals (
    id INTEGER PRIMARY KEY AUTOINCREMENT,
    day TEXT NOT NULL,
    created_at INTEGER NOT NULL,
    food_name TEXT NOT NULL,
    servings REAL NOT NULL CHECK (servings > 0),
    calories REAL NOT NULL CHECK (calories >= 0),
    protein_g REAL NOT NULL CHECK (protein_g >= 0),
    carbs_g REAL NOT NULL CHECK (carbs_g >= 0),
    fat_g REAL NOT NULL CHECK (fat_g >= 0),
    source TEXT NOT NULL
  );
  CREATE INDEX meals_day ON meals (day);

  -- One row per change, so past days keep the targets they had at the time.
  CREATE TABLE goals (
    effective_day TEXT PRIMARY KEY,
    calories REAL NOT NULL,
    protein_g REAL NOT NULL,
    carbs_g REAL NOT NULL,
    fat_g REAL NOT NULL
  );

  CREATE TABLE settings (
    key TEXT PRIMARY KEY,
    value TEXT NOT NULL
  );
  `,
];

export async function migrate(db: Db): Promise<void> {
  await db.execAsync('PRAGMA journal_mode = WAL');
  const row = await db.getFirstAsync<{ user_version: number }>('PRAGMA user_version');
  for (let version = row?.user_version ?? 0; version < MIGRATIONS.length; version++) {
    try {
      await db.execAsync(
        `BEGIN; ${MIGRATIONS[version]} PRAGMA user_version = ${version + 1}; COMMIT;`,
      );
    } catch (error) {
      await db.execAsync('ROLLBACK').catch(() => {});
      throw error;
    }
  }
}

export async function addMeal(db: Db, meal: MealInput, createdAt = Date.now()): Promise<number> {
  const result = await db.runAsync(
    `INSERT INTO meals (day, created_at, food_name, servings, calories, protein_g, carbs_g, fat_g, source)
     VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?)`,
    [
      meal.day,
      createdAt,
      meal.food_name,
      meal.servings,
      meal.calories,
      meal.protein_g,
      meal.carbs_g,
      meal.fat_g,
      meal.source,
    ],
  );
  return result.lastInsertRowId;
}

export async function updateMeal(
  db: Db,
  id: number,
  meal: Omit<MealInput, 'day' | 'source'>,
): Promise<void> {
  await db.runAsync(
    `UPDATE meals SET food_name = ?, servings = ?, calories = ?, protein_g = ?, carbs_g = ?, fat_g = ?
     WHERE id = ?`,
    [meal.food_name, meal.servings, meal.calories, meal.protein_g, meal.carbs_g, meal.fat_g, id],
  );
}

export async function deleteMeal(db: Db, id: number): Promise<void> {
  await db.runAsync('DELETE FROM meals WHERE id = ?', [id]);
}

export function getMeal(db: Db, id: number): Promise<Meal | null> {
  return db.getFirstAsync<Meal>('SELECT * FROM meals WHERE id = ?', [id]);
}

export function getMealsForDay(db: Db, day: DayKey): Promise<Meal[]> {
  return db.getAllAsync<Meal>('SELECT * FROM meals WHERE day = ? ORDER BY created_at, id', [day]);
}

/** Targets in force on a day. Days before the first saved targets use the earliest ones. */
export async function getGoals(db: Db, day: DayKey): Promise<Goals> {
  const goals = await db.getFirstAsync<Goals>(
    `SELECT calories, protein_g, carbs_g, fat_g FROM goals
     ORDER BY effective_day <= ? DESC,
              CASE WHEN effective_day <= ? THEN effective_day END DESC,
              effective_day
     LIMIT 1`,
    [day, day],
  );
  return goals ?? DEFAULT_GOALS;
}

export async function saveGoals(db: Db, day: DayKey, goals: Goals): Promise<void> {
  await db.runAsync(
    `INSERT OR REPLACE INTO goals (effective_day, calories, protein_g, carbs_g, fat_g)
     VALUES (?, ?, ?, ?, ?)`,
    [day, goals.calories, goals.protein_g, goals.carbs_g, goals.fat_g],
  );
}

/** Every logged day, newest first. */
export function getHistory(db: Db): Promise<DaySummary[]> {
  return db.getAllAsync<DaySummary>(
    `SELECT day,
            COUNT(*) AS meal_count,
            SUM(calories * servings) AS calories,
            SUM(protein_g * servings) AS protein_g,
            SUM(carbs_g * servings) AS carbs_g,
            SUM(fat_g * servings) AS fat_g,
            COALESCE(
              (SELECT g.calories FROM goals g WHERE g.effective_day <= meals.day
               ORDER BY g.effective_day DESC LIMIT 1),
              (SELECT g.calories FROM goals g ORDER BY g.effective_day LIMIT 1),
              ${DEFAULT_GOALS.calories}
            ) AS goal_calories
     FROM meals GROUP BY day ORDER BY day DESC`,
  );
}

export async function getSetting(db: Db, key: string): Promise<string | null> {
  const row = await db.getFirstAsync<{ value: string }>(
    'SELECT value FROM settings WHERE key = ?',
    [key],
  );
  return row?.value ?? null;
}

export async function setSetting(db: Db, key: string, value: string): Promise<void> {
  await db.runAsync('INSERT OR REPLACE INTO settings (key, value) VALUES (?, ?)', [key, value]);
}
