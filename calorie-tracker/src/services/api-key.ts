import * as SecureStore from 'expo-secure-store';

const KEY = 'anthropic_api_key';

export function getApiKey(): Promise<string | null> {
  return SecureStore.getItemAsync(KEY);
}

/** Pasted keys often carry spaces or line breaks, which are never part of the key. */
export function cleanApiKey(input: string): string {
  return input.replace(/\s+/g, '');
}

export function looksLikeApiKey(key: string): boolean {
  return /^sk-ant-[\x21-\x7e]{10,}$/.test(key);
}

export function saveApiKey(key: string): Promise<void> {
  // Readable only while the phone is unlocked, and never copied to another device by a backup.
  return SecureStore.setItemAsync(KEY, key, {
    keychainAccessible: SecureStore.WHEN_UNLOCKED_THIS_DEVICE_ONLY,
  });
}

export function deleteApiKey(): Promise<void> {
  return SecureStore.deleteItemAsync(KEY);
}
