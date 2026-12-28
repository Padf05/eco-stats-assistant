export type Nutrition = {
  calories: number;
  protein_g: number;
  carbs_g: number;
  fat_g: number;
};

export const NUTRIENTS = ['calories', 'protein_g', 'carbs_g', 'fat_g'] as const;

export function round1(value: number): number {
  return Math.round(value * 10) / 10;
}

export function scale(n: Nutrition, servings: number): Nutrition {
  return {
    calories: n.calories * servings,
    protein_g: n.protein_g * servings,
    carbs_g: n.carbs_g * servings,
    fat_g: n.fat_g * servings,
  };
}

export function sum(items: Nutrition[]): Nutrition {
  return items.reduce<Nutrition>(
    (total, item) => ({
      calories: total.calories + item.calories,
      protein_g: total.protein_g + item.protein_g,
      carbs_g: total.carbs_g + item.carbs_g,
      fat_g: total.fat_g + item.fat_g,
    }),
    { calories: 0, protein_g: 0, carbs_g: 0, fat_g: 0 },
  );
}

/** Reads a typed number. Accepts a decimal comma; returns null when it isn't a non-negative number. */
export function parseNumber(text: string): number | null {
  const cleaned = text.trim().replace(',', '.');
  return /^(\d+\.?\d*|\.\d+)$/.test(cleaned) ? Number(cleaned) : null;
}
