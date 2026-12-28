import type { ReactNode } from 'react';
import {
  ActivityIndicator,
  KeyboardAvoidingView,
  Pressable,
  ScrollView,
  StyleSheet,
  Text,
  TextInput,
  View,
  type TextInputProps,
} from 'react-native';
import { useSafeAreaInsets } from 'react-native-safe-area-context';

import { useTheme } from '@/theme';

/** Scrolling screen body that keeps inputs above the keyboard. */
export function Screen({
  title,
  headerHeight = 0,
  children,
}: {
  title?: string;
  /** Height of a navigation header above this screen, if it has one. */
  headerHeight?: number;
  children: ReactNode;
}) {
  const theme = useTheme();
  const insets = useSafeAreaInsets();
  return (
    <KeyboardAvoidingView
      behavior="padding"
      keyboardVerticalOffset={headerHeight}
      style={{ flex: 1, backgroundColor: theme.background }}>
      <ScrollView
        keyboardShouldPersistTaps="handled"
        keyboardDismissMode="on-drag"
        contentContainerStyle={[
          styles.screen,
          { paddingTop: headerHeight ? 16 : insets.top + 16, paddingBottom: 32 },
        ]}>
        {title ? <Title>{title}</Title> : null}
        {children}
      </ScrollView>
    </KeyboardAvoidingView>
  );
}

export function Title({ children }: { children: ReactNode }) {
  return (
    <Text accessibilityRole="header" style={[styles.title, { color: useTheme().text }]}>
      {children}
    </Text>
  );
}

export function Heading({ children }: { children: ReactNode }) {
  return (
    <Text accessibilityRole="header" style={[styles.heading, { color: useTheme().text }]}>
      {children}
    </Text>
  );
}

export function Body({ children, muted }: { children: ReactNode; muted?: boolean }) {
  const theme = useTheme();
  return <Text style={[styles.body, { color: muted ? theme.muted : theme.text }]}>{children}</Text>;
}

export function ErrorText({ children }: { children: ReactNode }) {
  return (
    <Text
      selectable
      accessibilityRole="alert"
      accessibilityLiveRegion="polite"
      style={[styles.body, { color: useTheme().danger }]}>
      {children}
    </Text>
  );
}

export function Card({ children }: { children: ReactNode }) {
  return <View style={[styles.card, { backgroundColor: useTheme().surface }]}>{children}</View>;
}

export function Button({
  label,
  onPress,
  variant = 'primary',
  disabled,
  busy,
  icon,
}: {
  label: string;
  onPress: () => void;
  variant?: 'primary' | 'secondary' | 'danger';
  disabled?: boolean;
  busy?: boolean;
  icon?: ReactNode;
}) {
  const theme = useTheme();
  const color = { primary: theme.onAccent, secondary: theme.text, danger: theme.danger }[variant];
  const inactive = disabled || busy;
  return (
    <Pressable
      accessibilityRole="button"
      accessibilityLabel={label}
      accessibilityState={{ disabled: inactive, busy }}
      disabled={inactive}
      onPress={onPress}
      style={({ pressed }) => [
        styles.button,
        { backgroundColor: variant === 'primary' ? theme.accent : theme.raised },
        { opacity: disabled ? 0.4 : pressed ? 0.7 : 1 },
      ]}>
      {busy ? <ActivityIndicator color={color} /> : icon}
      <Text style={[styles.buttonLabel, { color }]}>{label}</Text>
    </Pressable>
  );
}

export function Field({
  label,
  unit,
  invalid,
  style,
  ...input
}: TextInputProps & { label: string; unit?: string; invalid?: boolean }) {
  const theme = useTheme();
  return (
    <View style={styles.field}>
      <Text style={[styles.label, { color: theme.muted }]}>{unit ? `${label} (${unit})` : label}</Text>
      <TextInput
        accessibilityLabel={unit ? `${label} in ${unit}` : label}
        placeholderTextColor={theme.muted}
        {...input}
        style={[
          styles.input,
          { color: theme.text, backgroundColor: theme.raised },
          { borderColor: invalid ? theme.danger : 'transparent' },
          style,
        ]}
      />
    </View>
  );
}

export function ProgressBar({ value, max, color }: { value: number; max: number; color: string }) {
  const percent = max > 0 ? Math.min(100, (value / max) * 100) : 0;
  return (
    <View style={[styles.track, { backgroundColor: useTheme().raised }]}>
      <View style={[styles.fill, { width: `${percent}%`, backgroundColor: color }]} />
    </View>
  );
}

const styles = StyleSheet.create({
  screen: { paddingHorizontal: 20, gap: 16, width: '100%', maxWidth: 640, alignSelf: 'center' },
  title: { fontSize: 30, fontWeight: '700', letterSpacing: -0.5 },
  heading: { fontSize: 18, fontWeight: '600' },
  body: { fontSize: 16, lineHeight: 22 },
  card: { borderRadius: 20, borderCurve: 'continuous', padding: 18, gap: 14 },
  button: {
    minHeight: 50,
    borderRadius: 14,
    borderCurve: 'continuous',
    paddingHorizontal: 18,
    paddingVertical: 12,
    flexDirection: 'row',
    alignItems: 'center',
    justifyContent: 'center',
    gap: 8,
  },
  buttonLabel: { fontSize: 16, fontWeight: '600', flexShrink: 1 },
  field: { gap: 6, flex: 1 },
  label: { fontSize: 14 },
  input: {
    minHeight: 48,
    borderRadius: 12,
    borderCurve: 'continuous',
    borderWidth: 1,
    paddingHorizontal: 14,
    paddingVertical: 10,
    fontSize: 17,
  },
  track: { height: 8, borderRadius: 4, overflow: 'hidden' },
  fill: { height: '100%', borderRadius: 4 },
});
