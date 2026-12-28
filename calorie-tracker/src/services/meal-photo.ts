import { ImageManipulator, SaveFormat } from 'expo-image-manipulator';
import * as ImagePicker from 'expo-image-picker';

import type { MealImage } from './anthropic';

export type MealPhoto = MealImage & { uri: string };

export class PhotoError extends Error {}

/** Long-edge limit: plenty to recognise food, while keeping uploads small and image tokens low. */
const MAX_EDGE = 1568;

async function prepare(asset: ImagePicker.ImagePickerAsset): Promise<MealPhoto> {
  const context = ImageManipulator.manipulate(asset.uri);
  if (Math.max(asset.width, asset.height) > MAX_EDGE) {
    context.resize(asset.width >= asset.height ? { width: MAX_EDGE } : { height: MAX_EDGE });
  }
  // Re-encoding also turns iPhone HEIC photos into JPEG, which the API accepts, and drops GPS data.
  const rendered = await context.renderAsync();
  const saved = await rendered.saveAsync({ base64: true, compress: 0.8, format: SaveFormat.JPEG });
  if (!saved.base64) throw new PhotoError("That photo couldn't be read. Try another one.");
  return { uri: saved.uri, base64: saved.base64, mediaType: 'image/jpeg' };
}

function toPhoto(result: ImagePicker.ImagePickerResult): Promise<MealPhoto> | null {
  return result.canceled || !result.assets[0] ? null : prepare(result.assets[0]);
}

/** Resolves to null when you back out of the camera. */
export async function takePhoto(): Promise<MealPhoto | null> {
  const permission = await ImagePicker.requestCameraPermissionsAsync();
  if (!permission.granted) {
    throw new PhotoError("Camera access is off. Turn it on in your phone's settings for this app.");
  }
  return toPhoto(await ImagePicker.launchCameraAsync({ mediaTypes: ['images'], quality: 1 }));
}

/** The system photo picker needs no permission: the app only sees the photo you choose. */
export async function pickPhoto(): Promise<MealPhoto | null> {
  return toPhoto(await ImagePicker.launchImageLibraryAsync({ mediaTypes: ['images'], quality: 1 }));
}

/** Android can restart the app while the camera is open; this recovers the photo afterwards. */
export async function recoverPhoto(): Promise<MealPhoto | null> {
  const result = await ImagePicker.getPendingResultAsync();
  return result && 'canceled' in result ? toPhoto(result) : null;
}
