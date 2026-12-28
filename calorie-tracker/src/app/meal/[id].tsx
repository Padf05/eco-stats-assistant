import { router, useLocalSearchParams } from 'expo-router';
import { useHeaderHeight } from 'expo-router/react-navigation';
import { useSQLiteContext } from 'expo-sqlite';
import { useCallback, useState } from 'react';
import { Alert } from 'react-native';

import { MealEditor, type MealDraft } from '@/components/meal-editor';
import { Body, Button, ErrorText, Screen } from '@/components/ui';
import { deleteMeal, getMeal, updateMeal } from '@/db';
import { useLoad } from '@/utils/use-load';

export default function EditMealScreen() {
  const db = useSQLiteContext();
  const id = Number(useLocalSearchParams<{ id: string }>().id);
  const headerHeight = useHeaderHeight();
  const [deleteFailed, setDeleteFailed] = useState(false);
  const { data: meal, error } = useLoad(useCallback(() => getMeal(db, id), [db, id]));

  const save = async (changes: MealDraft) => {
    await updateMeal(db, id, changes);
    router.back();
  };

  const confirmDelete = () =>
    Alert.alert('Delete this meal?', "This can't be undone.", [
      { text: 'Keep', style: 'cancel' },
      {
        text: 'Delete',
        style: 'destructive',
        onPress: () => deleteMeal(db, id).then(() => router.back(), () => setDeleteFailed(true)),
      },
    ]);

  return (
    <Screen headerHeight={headerHeight}>
      {error ? <ErrorText>{`This meal couldn't be loaded: ${error}`}</ErrorText> : null}
      {meal === null ? <Body muted>This meal no longer exists.</Body> : null}
      {meal ? (
        <>
          <MealEditor initial={meal} saveLabel="Save changes" onSave={save} />
          {deleteFailed ? <ErrorText>{"The meal couldn't be deleted. Try again."}</ErrorText> : null}
          <Button label="Delete meal" variant="danger" onPress={confirmDelete} />
        </>
      ) : null}
    </Screen>
  );
}
