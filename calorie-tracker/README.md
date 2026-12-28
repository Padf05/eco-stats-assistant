# Calorie Tracker

A private calorie tracker for your own phone. Describe a meal or take a photo, let Claude estimate
the calories and macros, correct the numbers, and save. Meals, targets and history live in SQLite on
the phone. The API key lives in the phone's secure storage. The only server it talks to is
`api.anthropic.com`, and only when you ask for an estimate.

## Run it with Expo Go

You need Node 22 or newer, and [Expo Go](https://expo.dev/go) (SDK 58) on your phone.

```sh
cd calorie-tracker
npm install
npx expo start
```

With the phone on the same Wi-Fi, scan the QR code using the Camera app (iPhone) or Expo Go
(Android). If it can't connect, run `npx expo start --tunnel`. The computer has to be running the
server whenever you open the app this way.

Then open **Settings**, paste an API key from <https://platform.claude.com>, and set your targets.

## Install it as its own app

This works without a computer nearby. Data in Expo Go doesn't carry over to an installed app.

- **Android, built in the cloud** (free Expo account): `npx eas-cli@latest build -p android --profile preview`,
  then open the link on your phone to install the APK.
- **Android, built locally** (Android Studio, phone on USB): `npx expo run:android --variant release`
- **iPhone, built locally** (Mac with Xcode, phone on USB): `npx expo run:ios --configuration Release --device`.
  With a free Apple ID the app stops opening after 7 days until you build it again; a paid Apple
  Developer account extends that to a year.

## Good to know

- Deleting the app deletes its data. There is no export or sync.
- Meal photos are sent to Anthropic for the estimate and are not kept in your log.
- Estimates are billed to your Anthropic account. Setting a monthly spend limit there is a good idea.

## Code

| Path | What it does |
|---|---|
| `src/app/` | Screens (Expo Router): four tabs plus `meal/[id]` for editing |
| `src/db/` | SQLite schema, migrations and queries |
| `src/services/` | Anthropic API client, answer parsing, API key, photos, model choice |
| `src/components/`, `src/theme.ts` | Shared UI and light/dark colours |

`npm run check` runs the type checker, linter and tests. Add packages with `npx expo install <name>`.
