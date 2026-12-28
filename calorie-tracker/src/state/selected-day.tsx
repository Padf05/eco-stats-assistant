import { createContext, use, useEffect, useMemo, useRef, useState, type ReactNode } from 'react';
import { AppState } from 'react-native';

import { today, type DayKey } from '@/utils/date';

type SelectedDay = { day: DayKey; setDay: (day: DayKey) => void; today: DayKey };

const SelectedDayContext = createContext<SelectedDay | null>(null);

/** The day being viewed, shared so that Add Meal logs to the day open on Home. */
export function SelectedDayProvider({ children }: { children: ReactNode }) {
  const [now, setNow] = useState(today);
  const [day, setDay] = useState(now);
  const lastToday = useRef(now);

  // Reopening the app on a new day moves on from "today", but leaves a past day you picked alone.
  useEffect(() => {
    const subscription = AppState.addEventListener('change', (state) => {
      const current = today();
      if (state !== 'active' || current === lastToday.current) return;
      const previous = lastToday.current;
      lastToday.current = current;
      setNow(current);
      setDay((selected) => (selected === previous ? current : selected));
    });
    return () => subscription.remove();
  }, []);

  const value = useMemo(() => ({ day, setDay, today: now }), [day, now]);
  return <SelectedDayContext value={value}>{children}</SelectedDayContext>;
}

export function useSelectedDay(): SelectedDay {
  const value = use(SelectedDayContext);
  if (!value) throw new Error('useSelectedDay needs a SelectedDayProvider');
  return value;
}
