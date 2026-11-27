import { describe, expect, it } from "bun:test";
import { existsSync } from "node:fs";
import path from "node:path";

interface PackageManifest {
  scripts?: Record<string, string | undefined>;
}

const ROOT = path.resolve(import.meta.dir, "..");
const AGENTS = await Bun.file(path.join(ROOT, "AGENTS.md")).text();
const ROOT_PACKAGE = (await Bun.file(
  path.join(ROOT, "package.json"),
).json()) as PackageManifest;

/** An ADR file name: a zero-padded number, a slug and the Markdown suffix. */
const ADR_FILE = /^(\d{4})-[a-z0-9]+(?:-[a-z0-9]+)*\.md$/;

/** The unit-test runners the repository does not use. */
const FOREIGN_TEST_RUNNERS = /\b(?:vitest|jest|mocha)\b/i;

/** The source trees whose files the documents may name by path. */
const SOURCE_ROOTS = /^(?:apps|packages|scripts)\//;

const GENERATED_SEGMENT = /^(?:\.|build$|coverage$|dist$|node_modules$)/;

function markdownFiles(pattern: string): string[] {
  return [...new Bun.Glob(pattern).scanSync({ cwd: ROOT })].sort();
}

function documentReferences(text: string): string[] {
  const pattern =
    /(?:^|[\s`(])((?:\.\/)?(?:docs\/(?:specs|adrs))\/[A-Za-z0-9._/-]+)/g;
  return [...text.matchAll(pattern)].flatMap((match) => {
    const reference = match[1]?.replace(/[.,;:]+$/, "");
    return reference === undefined ? [] : [reference];
  });
}

function namesFile(reference: string): boolean {
  if (/[<>*{}$]/.test(reference) || reference.endsWith("/")) {
    return false;
  }
  return (reference.split("/").at(-1) ?? "").includes(".");
}

function sourcePaths(text: string): string[] {
  return [...text.matchAll(/`([^`\n]+)`/g)].flatMap((match) => {
    const candidate = match[1];
    if (
      candidate === undefined ||
      !SOURCE_ROOTS.test(candidate) ||
      /\s/.test(candidate) ||
      !namesFile(candidate) ||
      candidate.split("/").some((segment) => GENERATED_SEGMENT.test(segment))
    ) {
      return [];
    }
    return [candidate];
  });
}

const SPEC_FILES = markdownFiles("docs/specs/*.md");
const ADR_FILES = markdownFiles("docs/adrs/*.md");

const REFERENCE_TEXTS = await Promise.all(
  ["AGENTS.md", "README.md", ...SPEC_FILES].map((file) =>
    Bun.file(path.join(ROOT, file)).text(),
  ),
);

const AGENTS_SPEC_REFERENCES = new Set(
  documentReferences(AGENTS).map((reference) => reference.replace(/^\.\//, "")),
);

const REFERENCES = [
  ...new Set(REFERENCE_TEXTS.flatMap(documentReferences).filter(namesFile)),
];

const MISSING_REFERENCES = REFERENCES.filter(
  (reference) => !existsSync(path.join(ROOT, reference)),
);

const SOURCE_REFERENCE_TEXTS = await Promise.all(
  ["AGENTS.md", "README.md", ...SPEC_FILES, ...ADR_FILES].map((file) =>
    Bun.file(path.join(ROOT, file)).text(),
  ),
);

const SOURCE_PATHS = [
  ...new Set(SOURCE_REFERENCE_TEXTS.flatMap(sourcePaths)),
].sort();

const MISSING_SOURCE_PATHS = SOURCE_PATHS.filter(
  (sourcePath) => !existsSync(path.join(ROOT, sourcePath)),
);

const ADR_NUMBERS = ADR_FILES.flatMap((file) => {
  const number = ADR_FILE.exec(path.basename(file))?.[1];
  return number === undefined ? [] : [Number(number)];
});

describe("document references", () => {
  it("reads the documents that carry references and finds some", () => {
    expect(REFERENCE_TEXTS.length).toBeGreaterThan(2);
    expect(REFERENCES).toContain(
      "docs/adrs/0001-hosting-cloud-run-neon-cloudflare.md",
    );
  });

  it("keeps every referenced spec and ADR on disk", () => {
    expect(MISSING_REFERENCES).toEqual([]);
  });
});

describe("source paths", () => {
  it("finds the source paths the documents name", () => {
    expect(SOURCE_PATHS.length).toBeGreaterThan(20);
    expect(SOURCE_PATHS).toContain("apps/web/src/navigation.tsx");
    expect(SOURCE_PATHS).toContain("packages/shared/src/gtd.ts");
    expect(SOURCE_PATHS).toContain("scripts/agent.sh");
  });

  it("keeps every referenced source path on disk", () => {
    expect(MISSING_SOURCE_PATHS).toEqual([]);
  });
});

describe("spec index", () => {
  it("links every spec from AGENTS.md", () => {
    const unlinked = SPEC_FILES.filter(
      (file) => !AGENTS_SPEC_REFERENCES.has(file),
    );
    expect(unlinked).toEqual([]);
  });
});

describe("ADR numbering", () => {
  it("names every ADR with a four-digit number and a slug", () => {
    expect(ADR_NUMBERS.length).toBe(ADR_FILES.length);
    expect(ADR_NUMBERS.length).toBeGreaterThan(0);
  });

  it("gives every ADR its own number, in monotonic order", () => {
    for (const [index, number] of ADR_NUMBERS.entries()) {
      if (index > 0) {
        expect(number).toBeGreaterThan(ADR_NUMBERS[index - 1] ?? 0);
      }
    }
  });
});

describe("test runner", () => {
  it("runs the root unit suite with Bun's test runner", () => {
    expect(ROOT_PACKAGE.scripts?.test).toContain("bun test");
  });

  it("names the same runner in AGENTS.md", () => {
    expect(AGENTS).toContain("bun:test");
    expect(AGENTS).not.toMatch(FOREIGN_TEST_RUNNERS);
  });
});
