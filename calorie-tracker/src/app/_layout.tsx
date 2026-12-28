import { DarkTheme, DefaultTheme, ThemeProvider } from 'expo-router/react-navigation';
import { Stack } from 'expo-router/stack';
import { SQLiteProvider } from 'expo-sqlite';
import { StatusBar } from 'expo-status-bar';
import { useColorScheme } from 'react-native';

import { DATABASE_NAME, migrate } from '@/db';
import { SelectedDayProvider } from '@/state/selected-day';
import { useTheme } from '@/theme';

// Shows a readable message with a retry button if the database can't be opened.
export { ErrorBoundary } from 'expo-router';

export default function RootLayout() {
  const theme = useTheme();
  const base = useColorScheme() === 'light' ? DefaultTheme : DarkTheme;
  const navigationTheme = {
    ...base,
    colors: {
      ...base.colors,
      primary: theme.accent,
      background: theme.background,
      card: theme.background,
      text: theme.text,
      border: theme.raised,
    },
  };
  return (
    <ThemeProvider value={navigationTheme}>
      <StatusBar style="auto" />
      <SQLiteProvider databaseName={DATABASE_NAME} onInit={migrate}>
        <SelectedDayProvider>
          <Stack>
            <Stack.Screen name="(tabs)" options={{ headerShown: false }} />
            <Stack.Screen
              name="meal/[id]"
              options={{
                title: 'Edit meal',
                headerBackButtonDisplayMode: 'minimal',
                headerShadowVisible: false,
              }}
            />
          </Stack>
        </SelectedDayProvider>
      </SQLiteProvider>
    </ThemeProvider>
  );
}
