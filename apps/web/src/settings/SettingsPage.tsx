import { deletedSchema } from "@relentless-groove/shared";
import { useState } from "react";
import { useAuth } from "../auth";
import { Button } from "../components/Button";
import { Card } from "../components/Card";
import { ConfirmDialog } from "../components/ConfirmDialog";
import { Select } from "../components/Select";
import { useCurrentUser } from "../CurrentUserProvider";
import { requestParsed } from "../fetchAuthed";
import { PwaInstallSection } from "../PwaInstall";
import { usePwa } from "../PwaContext";
import { formatNow, resolveTimeZone } from "../timeZone";
import { usePropDraft } from "../usePropDraft";

/** Every zone the runtime knows, with a short fallback for older browsers. */
function timeZones(current?: string | null): string[] {
  const supported = (
    Intl as unknown as { supportedValuesOf?: (key: string) => string[] }
  ).supportedValuesOf;
  const zones = supported?.("timeZone");
  const list =
    zones && zones.length > 0
      ? zones
      : [
          "UTC",
          "Europe/Oslo",
          "Europe/London",
          "Europe/Berlin",
          "America/New_York",
          "America/Chicago",
          "America/Denver",
          "America/Los_Angeles",
          "Asia/Tokyo",
          "Australia/Sydney",
        ];
  const withUtc = list.includes("UTC") ? list : ["UTC", ...list];
  return current && !withUtc.includes(current)
    ? [current, ...withUtc]
    : withUtc;
}

/** The account, its time zone, installation and deletion. */
export function SettingsPage() {
  const auth = useAuth();
  const pwa = usePwa();
  const { user, update, error } = useCurrentUser();
  const [busy, setBusy] = useState(false);
  const timeZoneDraft = usePropDraft(
    user?.timezone ?? "",
    (left, right) => left === right,
  );
  const [saveError, setSaveError] = useState<string | null>(null);
  const [confirmingDelete, setConfirmingDelete] = useState(false);
  const [deleteError, setDeleteError] = useState<string | null>(null);

  async function setTimeZone(value: string): Promise<void> {
    setBusy(true);
    setSaveError(null);
    try {
      await update({ timezone: value === "" ? null : value });
    } catch (err: unknown) {
      setSaveError(err instanceof Error ? err.message : String(err));
    } finally {
      setBusy(false);
    }
  }

  async function deleteAccount(): Promise<void> {
    setDeleteError(null);
    try {
      await requestParsed(
        "/api/me",
        auth,
        deletedSchema,
        "Deleting the account",
        { method: "DELETE" },
      );
      await auth.logout();
    } catch (err: unknown) {
      setDeleteError(err instanceof Error ? err.message : String(err));
    }
  }

  if (user === null) {
    return <p className="text-base text-muted-foreground">Loading settings…</p>;
  }

  const zone = resolveTimeZone(user.timezone);

  return (
    <div className="flex flex-col gap-4">
      <header className="flex flex-col gap-1">
        <h1 className="text-3xl font-bold tracking-tight">Settings</h1>
        <p className="text-base text-muted-foreground">
          Your account and the small number of preferences the app keeps.
        </p>
      </header>

      <Card as="section" className="flex flex-col gap-3">
        <h2 className="text-xl font-semibold">Account</h2>
        <p className="text-base">
          Signed in as <span className="font-medium">{user.sub}</span> ·{" "}
          <span className="capitalize">{user.role}</span>
        </p>
        {error && <p className="text-base text-destructive">Error: {error}</p>}
      </Card>

      <Card as="section" className="flex flex-col gap-3">
        <h2 className="text-xl font-semibold">Time zone</h2>
        <p className="text-base text-muted-foreground">
          Today is {formatNow(zone)} in {zone}. Routines use this date to decide
          which period they are in.
        </p>
        <label className="flex max-w-sm flex-col gap-1 text-sm text-muted-foreground">
          Display zone
          <Select
            value={timeZoneDraft.value}
            disabled={busy}
            onChange={(event) => {
              timeZoneDraft.update(event.target.value);
              void setTimeZone(event.target.value);
            }}
          >
            <option value="">Use the device&apos;s time zone</option>
            {timeZones(user.timezone).map((entry) => (
              <option key={entry} value={entry}>
                {entry}
              </option>
            ))}
          </Select>
        </label>
        {saveError && (
          <p className="text-base text-destructive">Error: {saveError}</p>
        )}
      </Card>

      <PwaInstallSection
        installed={pwa.installed}
        installable={pwa.installable}
        onInstall={() => void pwa.install()}
      />

      <Card as="section" className="flex flex-col gap-3">
        <h2 className="text-xl font-semibold text-destructive">
          Delete account
        </h2>
        <p className="text-base text-muted-foreground">
          Removing your account deletes every task, project, area and routine
          with it. This cannot be undone.
        </p>
        <Button
          type="button"
          variant="dangerStrong"
          size="lg"
          className="self-start"
          onClick={() => setConfirmingDelete(true)}
        >
          Delete my account
        </Button>
      </Card>

      {confirmingDelete && (
        <ConfirmDialog
          title="Delete your account?"
          description="Every task, project, area and routine will be deleted. You will be signed out."
          confirmLabel="Delete account"
          busy={busy}
          error={deleteError}
          onConfirm={() => void deleteAccount()}
          onCancel={() => setConfirmingDelete(false)}
          testId="delete-account-dialog"
        />
      )}
    </div>
  );
}
