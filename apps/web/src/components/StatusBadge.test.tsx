import { describe, expect, it } from "bun:test";
import { renderToStaticMarkup } from "react-dom/server";
import { StatusBadge } from "./StatusBadge";

describe("StatusBadge", () => {
  it("renders the status in a compact, capitalised badge", () => {
    const html = renderToStaticMarkup(<StatusBadge status="next" />);

    expect(html).toBe(
      '<span class="rounded border px-2 py-0.5 text-sm bg-muted capitalize">next</span>',
    );
  });

  it("renders every task status", () => {
    for (const status of [
      "inbox",
      "next",
      "waiting",
      "someday",
      "done",
    ] as const) {
      const html = renderToStaticMarkup(<StatusBadge status={status} />);

      expect(html).toContain(`>${status}</span>`);
    }
  });
});
