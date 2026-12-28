import Ionicons from '@expo/vector-icons/Ionicons';
import * as Haptics from 'expo-haptics';
import { router } from 'expo-router';
import { useSQLiteContext } from 'expo-sqlite';
import { useEffect, useRef, useState } from 'react';
import { Image, StyleSheet, View } from 'react-native';

import { DaySwitcher } from '@/components/day-switcher';
import { MealEditor, type MealDraft } from '@/components/meal-editor';
import { Body, Button, Card, ErrorText, Field, Screen } from '@/components/ui';
import { addMeal, type MealSource } from '@/db';
import { EstimateError, estimateMeal } from '@/services/anthropic';
import { getApiKey } from '@/services/api-key';
import {
  PhotoError,
  pickPhoto,
  recoverPhoto,
  takePhoto,
  type MealPhoto,
} from '@/services/meal-photo';
import { getModel } from '@/services/models';
import { useSelectedDay } from '@/state/selected-day';
import { useTheme } from '@/theme';

type Draft = { meal: MealDraft; source: MealSource };

const EMPTY: MealDraft = {
  food_name: '',
  servings: 1,
  calories: 0,
  protein_g: 0,
  carbs_g: 0,
  fat_g: 0,
};

export default function AddMealScreen() {
  const theme = useTheme();
  const db = useSQLiteContext();
  const { day } = useSelectedDay();
  const [description, setDescription] = useState('');
  const [photo, setPhoto] = useState<MealPhoto | null>(null);
  const [draft, setDraft] = useState<Draft | null>(null);
  const [estimating, setEstimating] = useState(false);
  const [error, setError] = useState<{ message: string; needsSettings?: boolean }>();
  const request = useRef<AbortController | null>(null);

  useEffect(() => {
    recoverPhoto().then(
      (recovered) => recovered && setPhoto(recovered),
      () => {},
    );
    return () => request.current?.abort();
  }, []);

  const choosePhoto = async (choose: () => Promise<MealPhoto | null>) => {
    setError(undefined);
    try {
      const chosen = await choose();
      if (chosen) setPhoto(chosen);
    } catch (cause) {
      setError({
        message:
          cause instanceof PhotoError ? cause.message : "That photo couldn't be opened. Try another.",
      });
    }
  };

  const estimate = async () => {
    const controller = new AbortController();
    request.current = controller;
    setError(undefined);
    setEstimating(true);
    try {
      const apiKey = await getApiKey();
      if (!apiKey) {
        setError({ message: 'Add your Anthropic API key in Settings first.', needsSettings: true });
        return;
      }
      const result = await estimateMeal({
        apiKey,
        model: await getModel(db),
        description,
        image: photo ?? undefined,
        signal: controller.signal,
      });
      setDraft({ meal: { ...result, servings: 1 }, source: photo ? 'photo' : 'text' });
    } catch (cause) {
      if (!(cause instanceof EstimateError)) {
        setError({ message: 'Something went wrong. Try again.' });
      } else if (cause.kind !== 'cancelled') {
        setError({ message: cause.message, needsSettings: cause.kind === 'auth' });
      }
    } finally {
      setEstimating(false);
    }
  };

  const save = async (meal: MealDraft) => {
    await addMeal(db, { ...meal, day, source: draft!.source });
    Haptics.notificationAsync(Haptics.NotificationFeedbackType.Success).catch(() => {});
    setDraft(null);
    setPhoto(null);
    setDescription('');
    router.navigate('/');
  };

  if (draft) {
    return (
      <Screen key="review" title="Check the numbers">
        <DaySwitcher />
        {photo ? <Image source={{ uri: photo.uri }} style={styles.thumbnail} /> : null}
        {draft.source === 'manual' ? null : (
          <Body muted>This is an estimate. Adjust anything that looks off before saving.</Body>
        )}
        <MealEditor initial={draft.meal} saveLabel="Save meal" onSave={save} />
        <Button label="Back" variant="secondary" onPress={() => setDraft(null)} />
      </Screen>
    );
  }

  return (
    <Screen key="input" title="Add a meal">
      <DaySwitcher />
      <Card>
        <Field
          label="What did you eat?"
          value={description}
          onChangeText={setDescription}
          placeholder="2 eggs and a slice of sourdough toast"
          multiline
          editable={!estimating}
          style={styles.description}
        />
        {photo ? (
          <>
            <Image
              source={{ uri: photo.uri }}
              accessibilityLabel="Your meal photo"
              style={styles.photo}
            />
            <Button
              label="Remove photo"
              variant="secondary"
              disabled={estimating}
              onPress={() => setPhoto(null)}
            />
          </>
        ) : (
          <View style={styles.row}>
            <View style={styles.half}>
              <Button
                label="Camera"
                variant="secondary"
                disabled={estimating}
                icon={<Ionicons name="camera-outline" size={20} color={theme.text} />}
                onPress={() => choosePhoto(takePhoto)}
              />
            </View>
            <View style={styles.half}>
              <Button
                label="Gallery"
                variant="secondary"
                disabled={estimating}
                icon={<Ionicons name="image-outline" size={20} color={theme.text} />}
                onPress={() => choosePhoto(pickPhoto)}
              />
            </View>
          </View>
        )}
      </Card>
      {error ? <ErrorText>{error.message}</ErrorText> : null}
      {error?.needsSettings ? (
        <Button
          label="Open Settings"
          variant="secondary"
          onPress={() => router.navigate('/settings')}
        />
      ) : null}
      <Button
        label={estimating ? 'Estimating…' : 'Estimate calories'}
        busy={estimating}
        disabled={!estimating && !description.trim() && !photo}
        onPress={estimate}
      />
      {estimating ? (
        <Button label="Cancel" variant="secondary" onPress={() => request.current?.abort()} />
      ) : (
        <Button
          label="Enter numbers myself"
          variant="secondary"
          onPress={() =>
            setDraft({ meal: { ...EMPTY, food_name: description.trim() }, source: 'manual' })
          }
        />
      )}
    </Screen>
  );
}

const styles = StyleSheet.create({
  description: { minHeight: 96, textAlignVertical: 'top' },
  photo: { width: '100%', aspectRatio: 4 / 3, borderRadius: 14 },
  thumbnail: { width: '100%', height: 140, borderRadius: 16 },
  row: { flexDirection: 'row', gap: 12 },
  half: { flex: 1 },
});
