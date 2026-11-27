import { describe, expect, it } from "bun:test";
import path from "node:path";

interface WorkflowStep {
  uses?: string;
  with?: Record<string, unknown>;
}

interface WorkflowJob {
  steps?: WorkflowStep[];
}

interface Workflow {
  jobs: Record<string, WorkflowJob>;
}

interface CompositeAction {
  runs?: { steps?: WorkflowStep[] };
}

const REPO_ROOT = path.resolve(import.meta.dir, "..");
const VERSION_FILE = ".bun-version";

const BUN_VERSION = (
  await Bun.file(path.join(REPO_ROOT, VERSION_FILE)).text()
).trim();

const WORKFLOW_FILES = ["ci.yml", "deploy.yml"] as const;
const SETUP_ACTION_FILE = ".github/actions/setup-bun-install/action.yml";

const WORKFLOWS = await Promise.all(
  WORKFLOW_FILES.map(async (file) => {
    const text = await Bun.file(
      path.join(REPO_ROOT, ".github", "workflows", file),
    ).text();
    return { file, text, parsed: Bun.YAML.parse(text) as Workflow };
  }),
);

const SETUP_ACTION_TEXT = await Bun.file(
  path.join(REPO_ROOT, SETUP_ACTION_FILE),
).text();
const SETUP_ACTION = Bun.YAML.parse(SETUP_ACTION_TEXT) as CompositeAction;

function allSteps(workflow: Workflow): WorkflowStep[] {
  return Object.values(workflow.jobs).flatMap((job) => job.steps ?? []);
}

describe("Bun version", () => {
  it("names one release, without a range or a tag prefix", () => {
    expect(BUN_VERSION).toMatch(/^\d+\.\d+\.\d+$/);
  });

  it("is installed through the version file by every setup-bun step", () => {
    const steps = [
      ...WORKFLOWS.flatMap(({ file, parsed }) =>
        allSteps(parsed).map((step) => ({ file, step })),
      ),
      ...(SETUP_ACTION.runs?.steps ?? []).map((step) => ({
        file: SETUP_ACTION_FILE,
        step,
      })),
    ].filter(({ step }) => step.uses === "oven-sh/setup-bun@v2");

    expect(steps.length).toBeGreaterThan(0);
    for (const { step } of steps) {
      expect(step.with?.["bun-version-file"]).toBe(VERSION_FILE);
      expect(Object.keys(step.with ?? {})).not.toContain("bun-version");
    }
  });

  it("is not repeated as a literal in a workflow or the action", () => {
    for (const { text } of [...WORKFLOWS, { text: SETUP_ACTION_TEXT }]) {
      expect(text).not.toMatch(/\bbun-version:\s*[^\s$]/);
      expect(text).not.toMatch(/\bbun-v\d/);
    }
  });

  it("is the tag the API image builds from", async () => {
    const files = [
      ...new Bun.Glob("**/Dockerfile").scanSync({ cwd: REPO_ROOT }),
    ];
    expect(files.length).toBeGreaterThan(0);
    for (const file of files) {
      const text = await Bun.file(path.join(REPO_ROOT, file)).text();
      const tags = [...text.matchAll(/^FROM\s+oven\/bun:(\S+)/gm)].map(
        (match) => match[1] ?? "",
      );
      expect(tags.length).toBeGreaterThan(0);
      for (const tag of tags) {
        expect(tag.split("-")[0]).toBe(BUN_VERSION);
      }
    }
  });

  it("is the version the coverage baseline was measured with", async () => {
    const coverage = await Bun.file(
      path.join(REPO_ROOT, "scripts", "coverage.ts"),
    ).text();
    expect(coverage).toContain(VERSION_FILE);
    expect(coverage).not.toMatch(/\bBun \d+\.\d+\.\d+\b/);
  });
});
