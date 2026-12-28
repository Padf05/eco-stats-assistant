import { router } from 'expo-router';
import { useSQLiteContext } from 'expo-sqlite';
import { useCallback } from 'react';
import { Pressable, StyleSheet, Text, View } from 'react-native';

import { DaySwitcher } from '@/components/day-switcher';
import { Body, Button, Card, ErrorText, Heading, ProgressBar, Screen } from '@/components/ui';
import { getGoals, getMealsForDay, type Goals, type Meal } from '@/db';
import { useSelectedDay } from '@/state/selected-day';
import { useTheme } from '@/theme';
import { scale, sum, type Nutrition } from '@/utils/nutrition';
import { useLoad } from '@/utils/use-load';

export default function HomeScreen() {
  const db = useSQLiteContext();
  const { day } = useSelectedDay();
  const { data, error, reload } = useLoad(
    useCallback(async () => {
      const [meals, goals] = await Promise.all([getMealsForDay(db, day), getGoals(db, day)]);
      return { meals, goals };
    }, [db, day]),
  );

  return (
    <Screen>
      <DaySwitcher />
      {error ? (
        <>
          <ErrorText>{`Your meals couldn't be loaded: ${error}`}</ErrorText>
          <Button label="Try again" variant="secondary" onPress={reload} />
        </>
      ) : null}
      {data ? (
        <>
          <Summary goals={data.goals} eaten={sum(data.meals.map((m) => scale(m, m.servings)))} />
          <Heading>Meals</Heading>
          {data.meals.length > 0 ? (
            <Card>
              {data.meals.map((meal) => (
                <MealRow key={meal.id} meal={meal} />
              ))}
            </Card>
          ) : (
            <Body muted>Nothing logged on this day yet.</Body>
          )}
          <Button label="Add a meal" onPress={() => router.navigate('/add')} />
        </>
      ) : null}
    </Screen>
  );
}

function Summary({ goals, eaten }: { goals: Goals; eaten: Nutrition }) {
  const theme = useTheme();
  const remaining = Math.round(goals.calories) - Math.round(eaten.calories);
  const over = remaining < 0;
  return (
    <Card>
      <View>
        <Text
          adjustsFontSizeToFit
          numberOfLines={1}
          style={[styles.remaining, { color: over ? theme.danger : theme.text }]}>
          {Math.abs(remaining).toLocaleString()}
        </Text>
        <Text style={[styles.caption, { color: theme.muted }]}>
          {over ? 'kcal over target' : 'kcal remaining'}
        </Text>
      </View>
      <ProgressBar
        value={eaten.calories}
        max={goals.calories}
        color={over ? theme.danger : theme.accent}
      />
      <Text style={[styles.detail, { color: theme.muted }]}>
        {Math.round(eaten.calories).toLocaleString()} eaten of{' '}
        {Math.round(goals.calories).toLocaleString()} kcal
      </Text>
      <View style={styles.macros}>
        <Macro label="Protein" value={eaten.protein_g} max={goals.protein_g} color={theme.protein} />
        <Macro label="Carbs" value={eaten.carbs_g} max={goals.carbs_g} color={theme.carbs} />
        <Macro label="Fat" value={eaten.fat_g} max={goals.fat_g} color={theme.fat} />
      </View>
    </Card>
  );
}

function Macro(props: { label: string; value: number; max: number; color: string }) {
  const theme = useTheme();
  return (
    <View style={styles.macro}>
      <View style={styles.macroText}>
        <Text style={[styles.macroLabel, { color: theme.text }]}>{props.label}</Text>
        <Text style={[styles.detail, { color: theme.muted }]}>
          {Math.round(props.value)} / {Math.round(props.max)} g
        </Text>
      </View>
      <ProgressBar value={props.value} max={props.max} color={props.color} />
    </View>
  );
}

function MealRow({ meal }: { meal: Meal }) {
  const theme = useTheme();
  const total = scale(meal, meal.servings);
  const details = [
    meal.servings === 1 ? null : `${meal.servings.toLocaleString()} servings`,
    `P ${Math.round(total.protein_g)}`,
    `C ${Math.round(total.carbs_g)}`,
    `F ${Math.round(total.fat_g)}`,
  ];
  return (
    <Pressable
      accessibilityRole="button"
      accessibilityHint="Opens this meal for editing"
      onPress={() => router.push({ pathname: '/meal/[id]', params: { id: meal.id } })}
      style={({ pressed }) => [styles.meal, { opacity: pressed ? 0.6 : 1 }]}>
      <View style={styles.mealText}>
        <Text style={[styles.mealName, { color: theme.text }]}>{meal.food_name}</Text>
        <Text style={[styles.detail, { color: theme.muted }]}>
          {details.filter(Boolean).join('  ')}
        </Text>
      </View>
      <Text style={[styles.mealCalories, { color: theme.text }]}>
        {Math.round(total.calories).toLocaleString()} kcal
      </Text>
    </Pressable>
  );
}

const styles = StyleSheet.create({
  remaining: { fontSize: 64, fontWeight: '700', letterSpacing: -2, fontVariant: ['tabular-nums'] },
  caption: { fontSize: 17 },
  detail: { fontSize: 14, fontVariant: ['tabular-nums'] },
  macros: { gap: 14, paddingTop: 6 },
  macro: { gap: 6 },
  macroText: { flexDirection: 'row', justifyContent: 'space-between', alignItems: 'baseline' },
  macroLabel: { fontSize: 16, fontWeight: '500' },
  meal: { flexDirection: 'row', alignItems: 'center', gap: 12, minHeight: 48 },
  mealText: { flex: 1, gap: 2 },
  mealName: { fontSize: 16, fontWeight: '500' },
  mealCalories: { fontSize: 16, fontWeight: '600', fontVariant: ['tabular-nums'] },
});
