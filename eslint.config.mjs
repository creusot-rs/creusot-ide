import { fileURLToPath, URL } from "node:url";
import { defineConfig, includeIgnoreFile } from "eslint/config";
import eslint from "@eslint/js";
import tseslint from "typescript-eslint";

export default defineConfig(
  includeIgnoreFile(fileURLToPath(new URL(".gitignore", import.meta.url))),
  eslint.configs.recommended,
  tseslint.configs.recommended,
);
