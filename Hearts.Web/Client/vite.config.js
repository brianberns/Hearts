import { defineConfig } from "vite";

export default defineConfig({
    base: "./",   // the site is served from /Hearts
    server: {
        port: 8082,
        proxy: { "/Hearts/IHeartsApi": "http://127.0.0.1:5000" }
    }
});
