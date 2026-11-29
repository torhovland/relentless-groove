ALTER TABLE "routines" DROP CONSTRAINT "routines_cadence_period_check";--> statement-breakpoint
ALTER TABLE "routines" ADD COLUMN "cadence_every" integer DEFAULT 1 NOT NULL;--> statement-breakpoint
ALTER TABLE "routines" ADD COLUMN "cadence_start" text DEFAULT '1970-01-01' NOT NULL;--> statement-breakpoint
ALTER TABLE "tasks" ADD COLUMN "contexts" text[] DEFAULT '{}'::text[] NOT NULL;--> statement-breakpoint
ALTER TABLE "tasks" ADD COLUMN "delegated_to" text;--> statement-breakpoint
ALTER TABLE "tasks" ADD COLUMN "scheduled_time" text;--> statement-breakpoint
UPDATE "tasks" SET "contexts" = ARRAY["context"]::text[] WHERE "context" IS NOT NULL AND cardinality("contexts") = 0;--> statement-breakpoint
ALTER TABLE "routines" ADD CONSTRAINT "routines_cadence_every_check" CHECK ("routines"."cadence_every" > 0);--> statement-breakpoint
ALTER TABLE "routines" ADD CONSTRAINT "routines_cadence_start_check" CHECK (length("routines"."cadence_start") = 10);--> statement-breakpoint
ALTER TABLE "routines" ADD CONSTRAINT "routines_cadence_period_check" CHECK ("routines"."cadence_period" in ('day', 'week', 'month', 'year'));--> statement-breakpoint
ALTER TABLE "tasks" ADD CONSTRAINT "tasks_scheduled_time_check" CHECK ("tasks"."scheduled_time" is null or "tasks"."scheduled_time" ~ '^([01][0-9]|2[0-3]):[0-5][0-9]$');