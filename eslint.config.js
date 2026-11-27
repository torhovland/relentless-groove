import js from "@eslint/js";
import prettier from "eslint-config-prettier";
import jsxA11y from "eslint-plugin-jsx-a11y";
import reactHooks from "eslint-plugin-react-hooks";
import globals from "globals";
import tseslint from "typescript-eslint";
import local from "./eslint-rules/index.js";

export default tseslint.config(
  {
    ignores: [
      "**/node_modules/**",
      "**/dist/**",
      "**/build/**",
      "**/coverage/**",
    ],
  },
  js.configs.recommended,
  ...tseslint.configs.recommended,
  ...tseslint.configs.recommendedTypeChecked,
  {
    files: ["**/*.{ts,tsx}"],
    languageOptions: {
      parserOptions: {
        projectService: true,
        tsconfigRootDir: import.meta.dirname,
      },
    },
  },
  {
    files: ["**/*.{ts,tsx}"],
    rules: {
      "@typescript-eslint/no-unused-vars": [
        "error",
        {
          args: "after-used",
          argsIgnorePattern: "^_",
          caughtErrors: "all",
          caughtErrorsIgnorePattern: "^_",
          ignoreRestSiblings: true,
          vars: "all",
          varsIgnorePattern: "^_",
        },
      ],
    },
  },
  {
    files: ["**/*.{js,mjs,cjs,ts,tsx}"],
    plugins: { local },
    rules: {
      "local/consts-before-functions": "error",
    },
  },
  {
    // An optional value forwarded to another object is typed `T | undefined`
    // and passed straight through. See AGENTS.md.
    files: ["apps/api/src/**/*.ts"],
    ignores: ["**/*.test.ts", "src/testFixtures/**"],
    rules: {
      "local/no-optional-spread": "error",
    },
  },
  {
    // A conditional `className` is composed through `cn()` so conflicting
    // Tailwind utilities merge. See `docs/specs/web-component-library.md`.
    files: ["apps/web/**/*.{ts,tsx}"],
    rules: {
      "local/no-template-classname": "error",
    },
  },
  {
    // A web failure caught by the app goes through `reportError` so Sentry
    // sees it; a bare console call would bypass the report.
    files: ["apps/web/src/**/*.{ts,tsx}"],
    ignores: [
      "apps/web/src/**/*.test.{ts,tsx}",
      "apps/web/src/ErrorBoundary.tsx",
    ],
    rules: {
      "no-console": "error",
    },
  },
  {
    // The service worker is plain JavaScript outside the TypeScript project and
    // runs in the worker global scope. The build replaces __PRECACHE_URLS__.
    files: ["apps/web/pwa/service-worker.js"],
    languageOptions: {
      globals: {
        ...globals.serviceworker,
        __PRECACHE_URLS__: "readonly",
      },
    },
  },
  {
    files: ["apps/web/src/main.tsx"],
    rules: {
      "no-console": ["error", { allow: ["warn"] }],
    },
  },
  {
    // A function is bounded in length, branching and positional arguments so a
    // growing handler is split instead of becoming unreviewable.
    files: ["**/*.{ts,tsx}"],
    ignores: ["**/*.test.{ts,tsx}", "**/*.d.ts"],
    rules: {
      complexity: ["error", 30],
      "max-lines-per-function": ["error", 200],
      "max-params": ["error", 5],
    },
  },
  {
    files: ["**/*.{js,mjs,cjs}"],
    ...tseslint.configs.disableTypeChecked,
  },
  {
    // The root scripts belong to no workspace package, so they are checked by
    // the root `tsconfig.scripts.json` project.
    files: ["scripts/**/*.{ts,tsx}"],
    languageOptions: {
      globals: globals.node,
      parserOptions: {
        project: ["./tsconfig.scripts.json"],
        projectService: false,
        tsconfigRootDir: import.meta.dirname,
      },
    },
  },
  {
    files: ["apps/api/**/*.{ts,tsx}"],
    languageOptions: {
      globals: globals.node,
    },
  },
  {
    // The accessibility rules run only on the React surface. See
    // `docs/specs/accessibility-lint.md`.
    ...jsxA11y.flatConfigs.recommended,
    files: ["apps/web/**/*.{ts,tsx}"],
    languageOptions: {
      ...jsxA11y.flatConfigs.recommended.languageOptions,
      globals: globals.browser,
    },
    settings: {
      "jsx-a11y": {
        components: {
          Input: "input",
          Select: "select",
          Textarea: "textarea",
        },
      },
    },
    plugins: {
      ...jsxA11y.flatConfigs.recommended.plugins,
      "react-hooks": reactHooks,
    },
    rules: {
      ...jsxA11y.flatConfigs.recommended.rules,
      "react-hooks/rules-of-hooks": "error",
      "react-hooks/exhaustive-deps": "error",
    },
  },
  {
    // The API origin is read once, in `apps/web/src/apiUrl.ts`. A native
    // confirm bypasses the dialog primitive. See `docs/specs/modal-dialog.md`.
    files: ["apps/web/**/*.{ts,tsx}"],
    ignores: ["apps/web/src/apiUrl.ts"],
    rules: {
      "no-restricted-syntax": [
        "error",
        {
          selector: "CallExpression[callee.name='confirm']",
          message:
            "Open a ConfirmDialog from ./components/ConfirmDialog instead of a native confirm.",
        },
        {
          selector:
            "CallExpression[callee.object.name='window'][callee.property.name='confirm']",
          message:
            "Open a ConfirmDialog from ./components/ConfirmDialog instead of window.confirm.",
        },
        {
          selector: "MemberExpression[property.name='VITE_API_URL']",
          message:
            "Read the API origin from ./apiUrl, or pass an API path to requestParsed/fetchJsonAuthed.",
        },
      ],
    },
  },
  prettier,
);
