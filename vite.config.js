import { defineConfig } from 'vite';

// Relative base: the same build runs on GitHub Pages (under /secciones-nacionalidades/)
// and inside the Android and iOS shells.
export default defineConfig({
  base: './',
  // Phones that never update their WebView (Chrome 70+) must be able to parse the bundle and the CSS.
  build: { outDir: 'dist', target: ['chrome70', 'safari15'], chunkSizeWarningLimit: 800 },
  test: { include: ['tests/web/**/*.test.js'] },
});
