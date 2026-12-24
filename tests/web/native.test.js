import { beforeEach, expect, test, vi } from 'vitest';

const m = vi.hoisted(() => ({ requestPermissions: vi.fn(), share: vi.fn(), addListener: vi.fn(), exitApp: vi.fn(), remove: vi.fn(), impact: vi.fn(), native: true }));
vi.mock('@capacitor/core', () => ({ Capacitor: { isNativePlatform: () => m.native, getPlatform: () => 'android' } }));
vi.mock('@capacitor/geolocation', () => ({
  Geolocation: { requestPermissions: m.requestPermissions, getCurrentPosition: async () => ({ coords: { latitude: 38, longitude: -1 } }) },
}));
vi.mock('@capacitor/filesystem', () => ({
  Filesystem: { writeFile: async () => ({ uri: 'file:///x.csv' }) }, Directory: { Cache: 'CACHE' }, Encoding: { UTF8: 'utf8' },
}));
vi.mock('@capacitor/share', () => ({ Share: { share: m.share } }));
vi.mock('@capacitor/app', () => ({ App: { addListener: m.addListener, exitApp: m.exitApp } }));
vi.mock('@capacitor/haptics', () => ({ Haptics: { impact: m.impact }, ImpactStyle: { Light: 'LIGHT' } }));

const { currentPosition, saveTextFile, onBackButton, exitApp, hapticTap } = await import('../../src/native.js');

beforeEach(() => vi.resetAllMocks());

test('approximate location is enough', async () => {
  m.requestPermissions.mockResolvedValue({ location: 'denied', coarseLocation: 'granted' });
  await expect(currentPosition()).resolves.toEqual({ lat: 38, lng: -1 });
});

test('no location permission at all is reported as such', async () => {
  m.requestPermissions.mockResolvedValue({ location: 'denied', coarseLocation: 'denied' });
  await expect(currentPosition()).rejects.toThrow('permission');
});

test('closing the share sheet is not an error, a failed share is', async () => {
  m.share.mockRejectedValueOnce(new Error('Share canceled'));
  await expect(saveTextFile('x.csv', 'a', 'text/csv')).resolves.toBeUndefined();
  m.share.mockRejectedValueOnce(new Error('Unable to share'));
  await expect(saveTextFile('x.csv', 'a', 'text/csv')).rejects.toThrow('Unable to share');
});

test('the back button listener can be removed, and the app closed', async () => {
  m.addListener.mockResolvedValue({ remove: m.remove });
  const handler = () => {};
  await onBackButton(handler)();
  expect(m.addListener).toHaveBeenCalledWith('backButton', handler);
  expect(m.remove).toHaveBeenCalledOnce();
  await exitApp();
  expect(m.exitApp).toHaveBeenCalledOnce();
});

test('a tap gives a light impact, and a failed one is silent', async () => {
  await hapticTap();
  expect(m.impact).toHaveBeenCalledWith({ style: 'LIGHT' });
  m.impact.mockRejectedValueOnce(new Error('no vibrator'));
  await expect(hapticTap()).resolves.toBeUndefined();
});

test('a tap does nothing in the browser', async () => {
  vi.resetModules();
  m.native = false;
  try {
    const web = await import('../../src/native.js');
    await expect(web.hapticTap()).resolves.toBeUndefined();
  } finally {
    m.native = true;
  }
  expect(m.impact).not.toHaveBeenCalled();
});
