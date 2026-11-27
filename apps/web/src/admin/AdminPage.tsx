import { adminUserListSchema } from "@relentless-groove/shared";
import { Card } from "../components/Card";
import { formatDayMonthYear } from "../dateFormat";
import { useApiResource } from "../useApiResource";

/** The administrator's account list. */
export function AdminPage() {
  const { data, loading, error } = useApiResource(
    "/api/admin/users",
    adminUserListSchema,
    "Loading accounts",
  );

  if (loading && data === null) {
    return <p className="text-base text-muted-foreground">Loading accounts…</p>;
  }
  if (data === null) {
    return <p className="text-base text-destructive">Error: {error}</p>;
  }

  return (
    <div className="flex flex-col gap-4">
      <header className="flex flex-col gap-1">
        <h1 className="text-3xl font-bold tracking-tight">Admin</h1>
        <p className="text-base text-muted-foreground">
          The accounts provisioned in this environment.
        </p>
      </header>

      <Card as="section" className="overflow-x-auto">
        <table className="w-full border-collapse text-left text-base">
          <thead>
            <tr className="border-b text-sm text-muted-foreground">
              <th className="py-2 pr-4 font-medium">Id</th>
              <th className="py-2 pr-4 font-medium">Role</th>
              <th className="py-2 pr-4 font-medium">Time zone</th>
              <th className="py-2 font-medium">Joined</th>
            </tr>
          </thead>
          <tbody>
            {data.users.map((user) => (
              <tr key={user.id} className="border-b last:border-b-0">
                <td className="py-2 pr-4">{user.id}</td>
                <td className="py-2 pr-4 capitalize">{user.role}</td>
                <td className="py-2 pr-4">{user.timezone ?? "Device"}</td>
                <td className="py-2">
                  {formatDayMonthYear(user.createdAt.slice(0, 10))}
                </td>
              </tr>
            ))}
          </tbody>
        </table>
      </Card>
    </div>
  );
}
