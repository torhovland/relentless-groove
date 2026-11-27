import { describe, expect, it } from "bun:test";
import { currentUserSchema, userSettingsUpdateSchema } from "./user.js";

describe("time zone schemas", () => {
  it("accepts IANA zones and rejects unknown ones", () => {
    expect(
      userSettingsUpdateSchema.parse({ timezone: "Europe/Oslo" }).timezone,
    ).toBe("Europe/Oslo");
    expect(() =>
      userSettingsUpdateSchema.parse({ timezone: "Mars/Olympus_Mons" }),
    ).toThrow();
  });

  it("allows clearing the setting to use the device zone", () => {
    expect(userSettingsUpdateSchema.parse({ timezone: null })).toEqual({
      timezone: null,
    });
  });

  it("rejects an empty settings patch", () => {
    expect(() => userSettingsUpdateSchema.parse({})).toThrow();
  });
});

describe("currentUserSchema", () => {
  it("parses the signed-in user with their role", () => {
    const parsed = currentUserSchema.parse({
      sub: "auth0|person-123",
      role: "admin",
    });

    expect(parsed.sub).toBe("auth0|person-123");
    expect(parsed.role).toBe("admin");
    expect(parsed.timezone).toBeNull();
  });

  it("keeps a configured time zone", () => {
    const parsed = currentUserSchema.parse({
      sub: "auth0|person-123",
      role: "member",
      timezone: "Europe/Oslo",
    });

    expect(parsed.timezone).toBe("Europe/Oslo");
  });

  it("rejects a payload without a role", () => {
    expect(() =>
      currentUserSchema.parse({ sub: "auth0|person-123" }),
    ).toThrow();
  });

  it("rejects an unknown role", () => {
    expect(() =>
      currentUserSchema.parse({ sub: "auth0|person-123", role: "owner" }),
    ).toThrow();
  });
});
