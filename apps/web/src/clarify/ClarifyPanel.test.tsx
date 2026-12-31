import { describe, expect, it } from "bun:test";
import type { Project, Task } from "@relentless-groove/shared";
import { render, screen, waitFor } from "@testing-library/react";
import userEvent from "@testing-library/user-event";
import { AppStatusProvider } from "../AppStatus";
import { ClarifyPanel } from "./ClarifyPanel";

function task(overrides: Partial<Task> = {}): Task {
  return {
    id: 1,
    title: "Buy milk",
    notes: null,
    status: "inbox",
    context: null,
    contexts: [],
    delegatedTo: null,
    projectId: null,
    areaId: null,
    dueDate: null,
    scheduledDate: null,
    scheduledTime: null,
    completedAt: null,
    createdAt: "2026-12-31T09:00:00.000Z",
    updatedAt: "2026-12-31T09:00:00.000Z",
    ...overrides,
  };
}

function project(overrides: Partial<Project> = {}): Project {
  return {
    id: 9,
    name: "Plan the trip",
    outcome: null,
    status: "active",
    areaId: null,
    dueDate: null,
    createdAt: "2026-12-31T09:00:00.000Z",
    updatedAt: "2026-12-31T09:00:00.000Z",
    ...overrides,
  };
}

function json(body: unknown): Response {
  return new Response(JSON.stringify(body), {
    status: 200,
    headers: { "content-type": "application/json" },
  });
}

function jsonBody(body: BodyInit | null | undefined): unknown {
  if (typeof body !== "string") {
    throw new Error("Expected a JSON string body.");
  }
  return JSON.parse(body) as unknown;
}

function stubFetch(
  handler: (url: string, init?: RequestInit) => Promise<Response>,
): () => void {
  const originalFetch = globalThis.fetch;
  globalThis.fetch = Object.assign(
    (input: string | URL | Request, init?: RequestInit): Promise<Response> => {
      const url =
        typeof input === "string"
          ? input
          : input instanceof URL
            ? input.href
            : input.url;
      return handler(url, init);
    },
    { preconnect: originalFetch.preconnect },
  );
  return () => {
    globalThis.fetch = originalFetch;
  };
}

function renderPanel(onChanged: () => void = () => undefined): void {
  render(
    <AppStatusProvider>
      <ClarifyPanel
        inbox={[task()]}
        contextTags={[]}
        delegates={[]}
        now={{ date: "2026-12-31", time: "12:00" }}
        onChanged={onChanged}
      />
    </AppStatusProvider>,
  );
}

describe("ClarifyPanel", () => {
  it("defers the inbox item with its edited title", async () => {
    const user = userEvent.setup();
    let changes = 0;
    const calls: Array<{ url: string; init: RequestInit | undefined }> = [];
    const restoreFetch = stubFetch((url, init) => {
      calls.push({ url, init });
      return Promise.resolve(
        json(task({ title: "Buy oat milk", status: "next" })),
      );
    });

    try {
      renderPanel(() => {
        changes += 1;
      });
      const title = screen.getByLabelText("Title");
      await user.clear(title);
      await user.type(title, "Buy oat milk");
      await user.click(screen.getByRole("button", { name: "Defer" }));

      await waitFor(() => expect(changes).toBe(1));
      expect(calls).toHaveLength(1);
      expect(calls[0]?.url).toContain("/api/tasks/1");
      expect(calls[0]?.init?.method).toBe("PATCH");
      expect(jsonBody(calls[0]?.init?.body)).toEqual({
        title: "Buy oat milk",
        status: "next",
        contexts: [],
        projectId: null,
      });
    } finally {
      restoreFetch();
    }
  });

  it("creates a project named after the edited title", async () => {
    const user = userEvent.setup();
    const calls: Array<{ url: string; init: RequestInit | undefined }> = [];
    const restoreFetch = stubFetch((url, init) => {
      calls.push({ url, init });
      if (url.endsWith("/api/projects")) {
        return Promise.resolve(json(project()));
      }
      return Promise.resolve(
        json(task({ title: "Plan the trip", status: "next", projectId: 9 })),
      );
    });

    try {
      renderPanel();
      const title = screen.getByLabelText("Title");
      await user.clear(title);
      await user.type(title, "Plan the trip");
      await user.click(
        screen.getByLabelText("This takes more than one action"),
      );

      const projectField = screen.getByLabelText("Project");
      if (!(projectField instanceof HTMLInputElement)) {
        throw new Error("Expected a project input.");
      }
      expect(projectField.value).toBe("Plan the trip");

      await user.click(screen.getByRole("button", { name: "Defer" }));

      await waitFor(() => expect(calls).toHaveLength(2));
      expect(calls.map((call) => call.init?.method)).toEqual(["POST", "PATCH"]);
      expect(calls[0]?.url).toContain("/api/projects");
      expect(jsonBody(calls[0]?.init?.body)).toEqual({
        name: "Plan the trip",
      });
      expect(calls[1]?.url).toContain("/api/tasks/1");
      expect(jsonBody(calls[1]?.init?.body)).toEqual({
        title: "Plan the trip",
        status: "next",
        contexts: [],
        projectId: 9,
      });
    } finally {
      restoreFetch();
    }
  });
});
