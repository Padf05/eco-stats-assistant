import Ionicons from '@expo/vector-icons/Ionicons';
import { useState } from 'react';
import { Modal, Pressable, StyleSheet, Text, View } from 'react-native';

import { useSelectedDay } from '@/state/selected-day';
import { useTheme } from '@/theme';
import { addDays, formatDay, fromDayKey, monthGrid } from '@/utils/date';

import { Button } from './ui';

/** Previous / next day arrows, with a calendar behind the date for bigger jumps. */
export function DaySwitcher() {
  const theme = useTheme();
  const { day, setDay, today } = useSelectedDay();
  const [open, setOpen] = useState(false);
  return (
    <View style={styles.row}>
      <Arrow name="chevron-back" label="Previous day" onPress={() => setDay(addDays(day, -1))} />
      <Pressable
        accessibilityRole="button"
        accessibilityLabel={`${formatDay(day, today)}. Choose a date`}
        onPress={() => setOpen(true)}
        style={styles.current}>
        <Ionicons name="calendar-outline" size={18} color={theme.accent} />
        <Text style={[styles.day, { color: theme.text }]}>{formatDay(day, today)}</Text>
      </Pressable>
      <Arrow
        name="chevron-forward"
        label="Next day"
        disabled={day >= today}
        onPress={() => setDay(addDays(day, 1))}
      />
      {open ? <Calendar onClose={() => setOpen(false)} /> : null}
    </View>
  );
}

function Arrow({
  name,
  label,
  onPress,
  disabled,
}: {
  name: 'chevron-back' | 'chevron-forward';
  label: string;
  onPress: () => void;
  disabled?: boolean;
}) {
  return (
    <Pressable
      accessibilityRole="button"
      accessibilityLabel={label}
      accessibilityState={{ disabled }}
      disabled={disabled}
      onPress={onPress}
      style={[styles.arrow, { opacity: disabled ? 0.25 : 1 }]}>
      <Ionicons name={name} size={24} color={useTheme().text} />
    </Pressable>
  );
}

function Calendar({ onClose }: { onClose: () => void }) {
  const theme = useTheme();
  const { day, setDay, today } = useSelectedDay();
  const [month, setMonth] = useState(() => {
    const date = fromDayKey(day);
    return new Date(date.getFullYear(), date.getMonth(), 1);
  });
  const weeks = monthGrid(month.getFullYear(), month.getMonth());
  const moveMonth = (by: number) => setMonth(new Date(month.getFullYear(), month.getMonth() + by, 1));
  const now = fromDayKey(today);
  const isCurrentMonth =
    month.getFullYear() === now.getFullYear() && month.getMonth() === now.getMonth();
  const choose = (key: string) => {
    setDay(key);
    onClose();
  };

  return (
    <Modal transparent animationType="fade" onRequestClose={onClose}>
      <View style={styles.backdrop}>
        <Pressable accessibilityLabel="Close calendar" style={StyleSheet.absoluteFill} onPress={onClose} />
        <View accessibilityViewIsModal style={[styles.sheet, { backgroundColor: theme.surface }]}>
          <View style={styles.row}>
            <Arrow name="chevron-back" label="Previous month" onPress={() => moveMonth(-1)} />
            <Text style={[styles.day, { color: theme.text }]}>
              {month.toLocaleDateString(undefined, { month: 'long', year: 'numeric' })}
            </Text>
            <Arrow
              name="chevron-forward"
              label="Next month"
              disabled={isCurrentMonth}
              onPress={() => moveMonth(1)}
            />
          </View>
          <View style={styles.week}>
            {/* 1 January 2024 was a Monday. */}
            {[1, 2, 3, 4, 5, 6, 7].map((date) => (
              <Text key={date} style={[styles.weekday, { color: theme.muted }]}>
                {new Date(2024, 0, date).toLocaleDateString(undefined, { weekday: 'narrow' })}
              </Text>
            ))}
          </View>
          {weeks.map((week, index) => (
            <View key={index} style={styles.week}>
              {week.map((key, column) =>
                key ? (
                  <Pressable
                    key={key}
                    accessibilityRole="button"
                    accessibilityLabel={formatDay(key, today)}
                    accessibilityState={{ selected: key === day, disabled: key > today }}
                    disabled={key > today}
                    onPress={() => choose(key)}
                    style={[styles.cell, key === day && { backgroundColor: theme.accent }]}>
                    <Text
                      style={{
                        fontSize: 16,
                        fontWeight: key === today ? '700' : '400',
                        color: key === day ? theme.onAccent : key === today ? theme.accent : theme.text,
                        opacity: key > today ? 0.3 : 1,
                      }}>
                      {fromDayKey(key).getDate()}
                    </Text>
                  </Pressable>
                ) : (
                  <View key={column} style={styles.cell} />
                ),
              )}
            </View>
          ))}
          <Button label="Go to today" variant="secondary" onPress={() => choose(today)} />
        </View>
      </View>
    </Modal>
  );
}

const styles = StyleSheet.create({
  row: { flexDirection: 'row', alignItems: 'center', justifyContent: 'space-between' },
  arrow: { width: 44, height: 44, alignItems: 'center', justifyContent: 'center' },
  current: { flexDirection: 'row', alignItems: 'center', gap: 8, minHeight: 44, paddingHorizontal: 12 },
  day: { fontSize: 18, fontWeight: '600' },
  backdrop: { flex: 1, backgroundColor: 'rgba(0,0,0,0.6)', justifyContent: 'center', padding: 20 },
  sheet: {
    borderRadius: 24,
    borderCurve: 'continuous',
    padding: 16,
    gap: 6,
    width: '100%',
    maxWidth: 420,
    alignSelf: 'center',
  },
  week: { flexDirection: 'row' },
  weekday: { flex: 1, textAlign: 'center', fontSize: 13, paddingVertical: 6 },
  cell: { flex: 1, height: 44, borderRadius: 12, alignItems: 'center', justifyContent: 'center' },
});
