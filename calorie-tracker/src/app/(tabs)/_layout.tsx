import Ionicons from '@expo/vector-icons/Ionicons';
import { Tabs } from 'expo-router/js-tabs';
import type { ColorValue } from 'react-native';

import { useTheme } from '@/theme';

type IconName = 'today' | 'add-circle' | 'calendar' | 'settings';
type IconProps = { color: ColorValue; size: number; focused: boolean };

function tabIcon(name: IconName) {
  function TabIcon({ color, size, focused }: IconProps) {
    return <Ionicons name={focused ? name : `${name}-outline`} size={size} color={color as string} />;
  }
  return TabIcon;
}

const icons = {
  home: tabIcon('today'),
  add: tabIcon('add-circle'),
  history: tabIcon('calendar'),
  settings: tabIcon('settings'),
};

export default function TabLayout() {
  const theme = useTheme();
  return (
    <Tabs
      screenOptions={{
        headerShown: false,
        tabBarActiveTintColor: theme.accent,
        tabBarInactiveTintColor: theme.muted,
        tabBarHideOnKeyboard: true,
      }}>
      <Tabs.Screen name="index" options={{ title: 'Home', tabBarIcon: icons.home }} />
      <Tabs.Screen name="add" options={{ title: 'Add Meal', tabBarIcon: icons.add }} />
      <Tabs.Screen name="history" options={{ title: 'History', tabBarIcon: icons.history }} />
      <Tabs.Screen name="settings" options={{ title: 'Settings', tabBarIcon: icons.settings }} />
    </Tabs>
  );
}
