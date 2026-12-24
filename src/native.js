// What differs between the browser and the Android/iOS apps: where the user is,
// how a file leaves the app, Android's back button, and the vibration on a tap.
import { Capacitor } from '@capacitor/core';

export const isNative = Capacitor.isNativePlatform();

/** Current position as { lat, lng }. */
export async function currentPosition() {
  if (isNative) {
    const { Geolocation } = await import('@capacitor/geolocation');
    // Approximate is enough. Android 12+ lets the user grant only that, and then `location` stays denied.
    const perm = await Geolocation.requestPermissions({ permissions: ['coarseLocation'] });
    if (perm.location !== 'granted' && perm.coarseLocation !== 'granted') throw new Error('permission');
    const p = await Geolocation.getCurrentPosition({ enableHighAccuracy: false, timeout: 15000 });
    return { lat: p.coords.latitude, lng: p.coords.longitude };
  }
  return new Promise((resolve, reject) => {
    if (!navigator.geolocation) return reject(new Error('unsupported'));
    navigator.geolocation.getCurrentPosition(
      (p) => resolve({ lat: p.coords.latitude, lng: p.coords.longitude }),
      (e) => reject(new Error(e.code === 1 ? 'permission' : 'unavailable')),
      { enableHighAccuracy: false, timeout: 15000 },
    );
  });
}

/** Saves a text file: a download in the browser, the share sheet in the apps. */
export async function saveTextFile(filename, text, mime) {
  if (isNative) {
    const { Filesystem, Directory, Encoding } = await import('@capacitor/filesystem');
    const { Share } = await import('@capacitor/share');
    const { uri } = await Filesystem.writeFile({ path: filename, data: text, directory: Directory.Cache, encoding: Encoding.UTF8 });
    try {
      await Share.share({ title: filename, files: [uri] });
    } catch (e) {
      // Closing the share sheet rejects too, but it is not an error.
      if (!/cancel/i.test(e?.message ?? '')) throw e;
    }
    return;
  }
  const url = URL.createObjectURL(new Blob([text], { type: mime }));
  const a = Object.assign(document.createElement('a'), { href: url, download: filename });
  document.body.append(a);
  a.click();
  a.remove();
  setTimeout(() => URL.revokeObjectURL(url), 1000);
}

/** Calls `handler` on Android's back button. Returns a function that stops it; does nothing elsewhere. */
export function onBackButton(handler) {
  if (Capacitor.getPlatform() !== 'android') return () => {};
  const listener = import('@capacitor/app').then(({ App }) => App.addListener('backButton', handler));
  return () => listener.then((l) => l.remove());
}

/** Closes the app; does nothing in the browser. */
export async function exitApp() {
  if (!isNative) return;
  const { App } = await import('@capacitor/app');
  await App.exitApp();
}

/** A light tap the user can feel; does nothing in the browser. It never fails: the action matters, not the vibration. */
export async function hapticTap() {
  if (!isNative) return;
  try {
    const { Haptics, ImpactStyle } = await import('@capacitor/haptics');
    await Haptics.impact({ style: ImpactStyle.Light });
  } catch {
    // A device without a vibrator, or an app shell without the plugin.
  }
}
