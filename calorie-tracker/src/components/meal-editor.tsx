import { useState } from 'react';
import { Pressable, StyleSheet, Text, View } from 'react-native';

import { useTheme } from '@/theme';
import { NUTRIENTS, parseNumber, round1, scale, type Nutrition } from '@/utils/nutrition';

import { Button, Card, ErrorText, Field, Heading } from './ui';

export type MealDraft = Nutrition & { food_name: string; servings: number };

const LABELS = { calories: 'Calories', protein_g: 'Protein', carbs_g: 'Carbs', fat_g: 'Fat' };
const PRESETS = [0.5, 1, 1.5, 2];

/** Lets you correct a meal's numbers and how many servings you ate before saving. */
export function MealEditor({
  initial,
  saveLabel,
  onSave,
}: {
  initial: MealDraft;
  saveLabel: string;
  onSave: (meal: MealDraft) => Promise<void>;
}) {
  const theme = useTheme();
  const [name, setName] = useState(initial.food_name);
  const [servings, setServings] = useState(String(round2(initial.servings)));
  const [amounts, setAmounts] = useState(() => ({
    calories: String(initial.calories),
    protein_g: String(initial.protein_g),
    carbs_g: String(initial.carbs_g),
    fat_g: String(initial.fat_g),
  }));
  const [saving, setSaving] = useState(false);
  const [error, setError] = useState<string>();

  const servingCount = parseNumber(servings);
  const validServings = servingCount !== null && servingCount > 0;
  const parsed = {
    calories: parseNumber(amounts.calories),
    protein_g: parseNumber(amounts.protein_g),
    carbs_g: parseNumber(amounts.carbs_g),
    fat_g: parseNumber(amounts.fat_g),
  };
  const valid = validServings && NUTRIENTS.every((key) => parsed[key] !== null);
  const perServing = parsed as Nutrition;
  const total = valid ? scale(perServing, servingCount) : null;

  const save = async () => {
    if (!valid) return;
    setSaving(true);
    setError(undefined);
    try {
      await onSave({ ...perServing, food_name: name.trim() || 'Meal', servings: servingCount });
    } catch {
      setError("The meal couldn't be saved. Try again.");
      setSaving(false);
    }
  };

  const amountField = (key: keyof Nutrition) => (
    <Field
      label={LABELS[key]}
      unit={key === 'calories' ? 'kcal' : 'g'}
      value={amounts[key]}
      onChangeText={(text) => setAmounts((current) => ({ ...current, [key]: text }))}
      invalid={parsed[key] === null}
      keyboardType="decimal-pad"
      selectTextOnFocus
    />
  );

  return (
    <>
      <Card>
        <Field label="Meal" value={name} onChangeText={setName} placeholder="Name this meal" multiline />
      </Card>
      <Card>
        <Heading>Per serving</Heading>
        <View style={styles.row}>
          {amountField('calories')}
          {amountField('protein_g')}
        </View>
        <View style={styles.row}>
          {amountField('carbs_g')}
          {amountField('fat_g')}
        </View>
      </Card>
      <Card>
        <Field
          label="Servings eaten"
          value={servings}
          onChangeText={setServings}
          invalid={!validServings}
          keyboardType="decimal-pad"
          selectTextOnFocus
        />
        <View style={styles.row}>
          {PRESETS.map((preset) => {
            const selected = servingCount === preset;
            return (
              <Pressable
                key={preset}
                accessibilityRole="button"
                accessibilityLabel={`${preset} servings`}
                accessibilityState={{ selected }}
                onPress={() => setServings(String(preset))}
                style={[styles.preset, { backgroundColor: selected ? theme.accent : theme.raised }]}>
                <Text style={[styles.presetText, { color: selected ? theme.onAccent : theme.text }]}>
                  {preset}×
                </Text>
              </Pressable>
            );
          })}
        </View>
      </Card>
      <View style={styles.total}>
        <Text style={[styles.totalCalories, { color: theme.text }]}>
          {total ? Math.round(total.calories).toLocaleString() : '–'} kcal
        </Text>
        <Text style={[styles.totalMacros, { color: theme.muted }]}>
          {total
            ? `${round1(total.protein_g)} g protein · ${round1(total.carbs_g)} g carbs · ${round1(total.fat_g)} g fat`
            : 'Fill in every number to save.'}
        </Text>
      </View>
      {error ? <ErrorText>{error}</ErrorText> : null}
      <Button label={saveLabel} onPress={save} disabled={!valid} busy={saving} />
    </>
  );
}

function round2(value: number): number {
  return Math.round(value * 100) / 100;
}

const styles = StyleSheet.create({
  row: { flexDirection: 'row', gap: 12 },
  preset: {
    flex: 1,
    minHeight: 44,
    borderRadius: 12,
    borderCurve: 'continuous',
    alignItems: 'center',
    justifyContent: 'center',
  },
  presetText: { fontSize: 16, fontWeight: '600' },
  total: { alignItems: 'center', gap: 4, paddingVertical: 4 },
  totalCalories: { fontSize: 32, fontWeight: '700', fontVariant: ['tabular-nums'] },
  totalMacros: { fontSize: 15, textAlign: 'center' },
});
