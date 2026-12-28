import { router } from 'expo-router';
import { useSQLiteContext } from 'expo-sqlite';
import { useCallback } from 'react';
import { FlatList, Pressable, StyleSheet, Text, View } from 'react-native';
import { useSafeAreaInsets } from 'react-native-safe-area-context';

import { Body, Button, ErrorText, ProgressBar, Title } from '@/components/ui';
import { getHistory, type DaySummary } from '@/db';
import { useSelectedDay } from '@/state/selected-day';
import { useTheme } from '@/theme';
import { addDays, formatDay } from '@/utils/date';
import { useLoad } from '@/utils/use-load';

export default function HistoryScreen() {
  const theme = useTheme();
  const insets = useSafeAreaInsets();
  const db = useSQLiteContext();
  const { today } = useSelectedDay();
  const { data, error, reload } = useLoad(useCallback(() => getHistory(db), [db]));

  // Today is still in progress, so the average covers the seven days before it.
  const week = data?.filter((entry) => entry.day < today && entry.day >= addDays(today, -7)) ?? [];
  const average = week.reduce((total, entry) => total + entry.calories, 0) / week.length;

  return (
    <FlatList
      style={{ backgroundColor: theme.background }}
      contentContainerStyle={[styles.content, { paddingTop: insets.top + 16 }]}
      data={data ?? []}
      keyExtractor={(entry) => entry.day}
      renderItem={({ item }) => <DayRow entry={item} />}
      ListHeaderComponent={
        <View style={styles.header}>
          <Title>History</Title>
          {week.length > 0 ? (
            <Body muted>
              {`Last 7 days: ${Math.round(average).toLocaleString()} kcal a day on average, over ${week.length} logged ${week.length === 1 ? 'day' : 'days'}.`}
            </Body>
          ) : null}
          {error ? (
            <>
              <ErrorText>{`Your history couldn't be loaded: ${error}`}</ErrorText>
              <Button label="Try again" variant="secondary" onPress={reload} />
            </>
          ) : null}
        </View>
      }
      ListEmptyComponent={data ? <Body muted>Days you log will show up here.</Body> : undefined}
    />
  );
}

function DayRow({ entry }: { entry: DaySummary }) {
  const theme = useTheme();
  const { setDay, today } = useSelectedDay();
  const over = Math.round(entry.calories) > Math.round(entry.goal_calories);
  return (
    <Pressable
      accessibilityRole="button"
      accessibilityHint="Opens this day"
      onPress={() => {
        setDay(entry.day);
        router.navigate('/');
      }}
      style={({ pressed }) => [
        styles.row,
        { backgroundColor: theme.surface, opacity: pressed ? 0.7 : 1 },
      ]}>
      <View style={styles.line}>
        <Text style={[styles.day, { color: theme.text }]}>{formatDay(entry.day, today)}</Text>
        <Text style={[styles.calories, { color: over ? theme.danger : theme.text }]}>
          {Math.round(entry.calories).toLocaleString()} /{' '}
          {Math.round(entry.goal_calories).toLocaleString()} kcal
        </Text>
      </View>
      <ProgressBar
        value={entry.calories}
        max={entry.goal_calories}
        color={over ? theme.danger : theme.accent}
      />
      <Text style={[styles.detail, { color: theme.muted }]}>
        {entry.meal_count} {entry.meal_count === 1 ? 'meal' : 'meals'} · {Math.round(entry.protein_g)} g
        protein · {Math.round(entry.carbs_g)} g carbs · {Math.round(entry.fat_g)} g fat
      </Text>
    </Pressable>
  );
}

const styles = StyleSheet.create({
  content: {
    paddingHorizontal: 20,
    paddingBottom: 32,
    gap: 12,
    width: '100%',
    maxWidth: 640,
    alignSelf: 'center',
  },
  header: { gap: 12, paddingBottom: 4 },
  row: { borderRadius: 18, borderCurve: 'continuous', padding: 16, gap: 10 },
  line: { flexDirection: 'row', flexWrap: 'wrap', justifyContent: 'space-between', gap: 8 },
  day: { fontSize: 16, fontWeight: '600' },
  calories: { fontSize: 15, fontVariant: ['tabular-nums'] },
  detail: { fontSize: 14 },
});
