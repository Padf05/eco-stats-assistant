import { useColorScheme } from 'react-native';

const dark = {
  background: '#121311',
  surface: '#1D1F1B',
  raised: '#2A2D27',
  text: '#F2F3EC',
  muted: '#A3A89A',
  accent: '#A5D66F',
  onAccent: '#16200B',
  protein: '#F08A72',
  carbs: '#EDBF57',
  fat: '#7DB4E6',
  danger: '#FF8A7A',
};

const light: typeof dark = {
  background: '#F5F6F1',
  surface: '#FFFFFF',
  raised: '#E8EBE0',
  text: '#1A1D16',
  muted: '#5F6558',
  accent: '#3F7420',
  onAccent: '#FFFFFF',
  protein: '#CF5238',
  carbs: '#B98412',
  fat: '#2F78B7',
  danger: '#B93423',
};

export type Theme = typeof dark;

export function useTheme(): Theme {
  return useColorScheme() === 'light' ? light : dark;
}
