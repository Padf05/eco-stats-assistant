import { useFocusEffect } from 'expo-router';
import { useCallback, useState } from 'react';

type State<T> = { load: () => Promise<T>; data?: T; error?: string };

/**
 * Loads data every time the screen comes into focus. Wrap `load` in useCallback.
 * `data` is undefined until the current `load` finishes, so one day never shows another day's meals.
 */
export function useLoad<T>(load: () => Promise<T>) {
  const [state, setState] = useState<State<T>>({ load });

  const reload = useCallback(async () => {
    try {
      const data = await load();
      setState({ load, data });
    } catch (error) {
      setState({ load, error: error instanceof Error ? error.message : String(error) });
    }
  }, [load]);

  useFocusEffect(
    useCallback(() => {
      let active = true;
      load().then(
        (data) => active && setState({ load, data }),
        (error) => active && setState({ load, error: String(error?.message ?? error) }),
      );
      return () => {
        active = false;
      };
    }, [load]),
  );

  const current = state.load === load ? state : undefined;
  return { data: current?.data, error: current?.error, reload };
}
