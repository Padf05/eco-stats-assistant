import Ionicons from '@expo/vector-icons/Ionicons';
import { useSQLiteContext } from 'expo-sqlite';
import { useCallback, useState } from 'react';
import { Alert, Pressable, StyleSheet, Text, View } from 'react-native';

import { Body, Button, Card, ErrorText, Field, Heading, Screen } from '@/components/ui';
import { getGoals, saveGoals, type Goals } from '@/db';
import {
  cleanApiKey,
  deleteApiKey,
  getApiKey,
  looksLikeApiKey,
  saveApiKey,
} from '@/services/api-key';
import { getModel, MODELS, saveModel, type ModelId } from '@/services/models';
import { useSelectedDay } from '@/state/selected-day';
import { useTheme } from '@/theme';
import { NUTRIENTS, parseNumber } from '@/utils/nutrition';
import { useLoad } from '@/utils/use-load';

export default function SettingsScreen() {
  const db = useSQLiteContext();
  const { today } = useSelectedDay();
  const goals = useLoad(useCallback(() => getGoals(db, today), [db, today]));
  const model = useLoad(useCallback(() => getModel(db), [db]));
  const hasKey = useLoad(useCallback(async () => (await getApiKey()) !== null, []));
  const error = goals.error ?? model.error ?? hasKey.error;

  return (
    <Screen title="Settings">
      {error ? <ErrorText>{`Some settings couldn't be loaded: ${error}`}</ErrorText> : null}
      {goals.data ? <GoalsForm key={JSON.stringify(goals.data)} goals={goals.data} onSaved={goals.reload} /> : null}
      {model.data ? <ModelPicker selected={model.data} onSaved={model.reload} /> : null}
      {hasKey.data === undefined ? null : <ApiKeyForm hasKey={hasKey.data} onChanged={hasKey.reload} />}
    </Screen>
  );
}

function GoalsForm({ goals, onSaved }: { goals: Goals; onSaved: () => void }) {
  const db = useSQLiteContext();
  const { today } = useSelectedDay();
  const [text, setText] = useState(() => ({
    calories: String(goals.calories),
    protein_g: String(goals.protein_g),
    carbs_g: String(goals.carbs_g),
    fat_g: String(goals.fat_g),
  }));
  const [error, setError] = useState(false);

  const parsed = {
    calories: parseNumber(text.calories),
    protein_g: parseNumber(text.protein_g),
    carbs_g: parseNumber(text.carbs_g),
    fat_g: parseNumber(text.fat_g),
  };
  const valid = NUTRIENTS.every((key) => parsed[key] !== null) && parsed.calories! > 0;
  const changed = NUTRIENTS.some((key) => parsed[key] !== goals[key]);

  const save = async () => {
    try {
      await saveGoals(db, today, parsed as Goals);
      onSaved();
    } catch {
      setError(true);
    }
  };

  const field = (key: keyof Goals, label: string, unit: string) => (
    <Field
      label={label}
      unit={unit}
      value={text[key]}
      onChangeText={(value) => setText((current) => ({ ...current, [key]: value }))}
      invalid={parsed[key] === null || (key === 'calories' && parsed.calories === 0)}
      keyboardType="decimal-pad"
      selectTextOnFocus
    />
  );

  return (
    <Card>
      <Heading>Daily targets</Heading>
      <View style={styles.row}>
        {field('calories', 'Calories', 'kcal')}
        {field('protein_g', 'Protein', 'g')}
      </View>
      <View style={styles.row}>
        {field('carbs_g', 'Carbs', 'g')}
        {field('fat_g', 'Fat', 'g')}
      </View>
      {error ? <ErrorText>{"Your targets couldn't be saved. Try again."}</ErrorText> : null}
      <Button
        label={changed ? 'Save targets' : 'Targets saved'}
        disabled={!valid || !changed}
        onPress={save}
      />
      <Body muted>New targets apply from today. Earlier days keep the ones they had.</Body>
    </Card>
  );
}

function ModelPicker({ selected, onSaved }: { selected: ModelId; onSaved: () => void }) {
  const theme = useTheme();
  const db = useSQLiteContext();
  const [error, setError] = useState(false);

  const choose = async (id: ModelId) => {
    try {
      await saveModel(db, id);
      setError(false);
      onSaved();
    } catch {
      setError(true);
    }
  };

  return (
    <Card>
      <Heading>Claude model</Heading>
      <View accessibilityRole="radiogroup" style={styles.models}>
        {MODELS.map((model) => {
          const checked = model.id === selected;
          return (
            <Pressable
              key={model.id}
              accessibilityRole="radio"
              accessibilityState={{ checked }}
              onPress={() => choose(model.id)}
              style={styles.model}>
              <Ionicons
                name={checked ? 'radio-button-on' : 'radio-button-off'}
                size={22}
                color={checked ? theme.accent : theme.muted}
              />
              <View style={styles.modelText}>
                <Text style={[styles.modelName, { color: theme.text }]}>{model.name}</Text>
                <Text style={[styles.modelNote, { color: theme.muted }]}>{model.note}</Text>
              </View>
            </Pressable>
          );
        })}
      </View>
      {error ? <ErrorText>{"The model couldn't be saved. Try again."}</ErrorText> : null}
    </Card>
  );
}

function ApiKeyForm({ hasKey, onChanged }: { hasKey: boolean; onChanged: () => void }) {
  const [text, setText] = useState('');
  const [error, setError] = useState<string>();

  const save = async () => {
    const key = cleanApiKey(text);
    if (!looksLikeApiKey(key)) {
      setError('That doesn\'t look like an Anthropic API key. It should start with "sk-ant-".');
      return;
    }
    try {
      await saveApiKey(key);
      setText('');
      setError(undefined);
      onChanged();
    } catch {
      setError("The key couldn't be saved securely on this phone. Try again.");
    }
  };

  const remove = () =>
    Alert.alert('Remove API key?', "You'll need to paste it again to get estimates.", [
      { text: 'Keep', style: 'cancel' },
      {
        text: 'Remove',
        style: 'destructive',
        onPress: () =>
          deleteApiKey().then(onChanged, () => setError("The key couldn't be removed. Try again.")),
      },
    ]);

  return (
    <Card>
      <Heading>Anthropic API key</Heading>
      <Body muted>
        {hasKey
          ? 'A key is saved in secure storage on this phone. It is only ever sent to Anthropic.'
          : 'Create a key at platform.claude.com, then paste it here. It stays in secure storage on this phone and is only ever sent to Anthropic.'}
      </Body>
      <Field
        label={hasKey ? 'Replace key' : 'Paste key'}
        value={text}
        onChangeText={setText}
        placeholder="sk-ant-…"
        secureTextEntry
        autoCapitalize="none"
        autoCorrect={false}
        autoComplete="off"
      />
      {error ? <ErrorText>{error}</ErrorText> : null}
      <Button label="Save key" disabled={!text.trim()} onPress={save} />
      {hasKey ? <Button label="Remove key" variant="danger" onPress={remove} /> : null}
    </Card>
  );
}

const styles = StyleSheet.create({
  row: { flexDirection: 'row', gap: 12 },
  models: { gap: 4 },
  model: { flexDirection: 'row', alignItems: 'center', gap: 12, minHeight: 52 },
  modelText: { flex: 1 },
  modelName: { fontSize: 16, fontWeight: '500' },
  modelNote: { fontSize: 14 },
});
