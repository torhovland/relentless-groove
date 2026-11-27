import { Badge } from "./Badge";

/** A workflow status as a compact, capitalised badge. */
export function StatusBadge({ status }: { status: string }) {
  return <Badge className="capitalize">{status}</Badge>;
}
