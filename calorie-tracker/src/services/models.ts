import { getSetting, setSetting, type Db } from '@/db';

export const MODELS = [
  { id: 'claude-opus-5-6', name: 'Opus 5.6', note: 'Most accurate' },
  { id: 'claude-sonnet-5-6', name: 'Sonnet 5.6', note: 'Balanced, about half the cost' },
  { id: 'claude-haiku-5-5', name: 'Haiku 5.5', note: 'Fastest and cheapest' },
] as const;

export type ModelId = (typeof MODELS)[number]['id'];

export const DEFAULT_MODEL: ModelId = 'claude-opus-5-6';

export async function getModel(db: Db): Promise<ModelId> {
  const saved = await getSetting(db, 'model');
  return MODELS.find((model) => model.id === saved)?.id ?? DEFAULT_MODEL;
}

export function saveModel(db: Db, model: ModelId): Promise<void> {
  return setSetting(db, 'model', model);
}
