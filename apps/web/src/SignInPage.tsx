import { Button } from "./components/Button";

interface SignInPageProps {
  onSignIn: () => void;
}

const HIGHLIGHTS = [
  {
    title: "A trusted inbox",
    body: "Capture anything in one line. Clarify it later into a next action, a waiting-for item, a project or a someday note.",
  },
  {
    title: "Next actions, by context",
    body: "See the very next physical step, grouped by the place or tool it needs, so you always know what to do now.",
  },
  {
    title: "Projects that keep moving",
    body: "Every outcome that needs more than one action stays visible. A project without a next action is flagged as stalled.",
  },
  {
    title: "Routines with a rhythm",
    body: "Set a cadence like 30 minutes every week, log the effort you put in, and let the app show what is due.",
  },
] as const;

/** Landing page for a visitor who is not signed in. */
export function SignInPage({ onSignIn }: SignInPageProps) {
  return (
    <main
      className="flex w-full flex-col gap-10 py-8 sm:py-14"
      data-testid="sign-in-page"
    >
      <section className="flex flex-col items-center gap-5 text-center">
        <p className="rounded-full border border-primary/40 bg-primary/10 px-3 py-1 text-sm font-medium text-primary">
          Getting Things Done, with a rhythm
        </p>
        <h1 className="max-w-3xl text-4xl font-bold tracking-tight sm:text-5xl">
          Keep every commitment in motion.
        </h1>
        <p className="max-w-2xl text-lg text-muted-foreground">
          Relentless Groove is a calm GTD system for the work that needs a next
          action and the work that needs a cadence. Capture it, clarify it, and
          keep the groove.
        </p>
        <Button variant="primary" size="hero" onClick={onSignIn}>
          Sign in
        </Button>
        <p className="max-w-xl text-sm text-muted-foreground">
          Sign in to open your inbox, next actions, projects and routines.
        </p>
      </section>

      <section aria-labelledby="how-it-works">
        <h2
          id="how-it-works"
          className="mb-4 text-center text-2xl font-semibold"
        >
          How it works
        </h2>
        <ul className="grid gap-4 sm:grid-cols-2">
          {HIGHLIGHTS.map((highlight) => (
            <li
              key={highlight.title}
              className="flex flex-col gap-2 rounded-lg border bg-card p-4 text-left"
            >
              <h3 className="text-lg font-medium">{highlight.title}</h3>
              <p className="text-base text-muted-foreground">
                {highlight.body}
              </p>
            </li>
          ))}
        </ul>
      </section>

      <p className="text-center text-base text-muted-foreground">
        Small steps, kept relentlessly.
      </p>
    </main>
  );
}
