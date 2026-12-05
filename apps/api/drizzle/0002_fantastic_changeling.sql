CREATE TABLE "scheduled_task_completions" (
	"id" serial PRIMARY KEY NOT NULL,
	"user_id" integer NOT NULL,
	"scheduled_task_id" integer NOT NULL,
	"date" text NOT NULL,
	"created_at" timestamp with time zone DEFAULT now() NOT NULL,
	CONSTRAINT "scheduled_task_completions_date_check" CHECK (length("scheduled_task_completions"."date") = 10)
);
--> statement-breakpoint
CREATE TABLE "scheduled_tasks" (
	"id" serial PRIMARY KEY NOT NULL,
	"user_id" integer NOT NULL,
	"title" text NOT NULL,
	"notes" text,
	"cadence_every" integer DEFAULT 1 NOT NULL,
	"cadence_period" text DEFAULT 'week' NOT NULL,
	"built_in" boolean DEFAULT false NOT NULL,
	"created_at" timestamp with time zone DEFAULT now() NOT NULL,
	"updated_at" timestamp with time zone DEFAULT now() NOT NULL,
	CONSTRAINT "scheduled_tasks_cadence_every_check" CHECK ("scheduled_tasks"."cadence_every" > 0),
	CONSTRAINT "scheduled_tasks_cadence_period_check" CHECK ("scheduled_tasks"."cadence_period" in ('day', 'week', 'month', 'year'))
);
--> statement-breakpoint
ALTER TABLE "scheduled_task_completions" ADD CONSTRAINT "scheduled_task_completions_user_id_users_id_fk" FOREIGN KEY ("user_id") REFERENCES "public"."users"("id") ON DELETE cascade ON UPDATE no action;--> statement-breakpoint
ALTER TABLE "scheduled_task_completions" ADD CONSTRAINT "scheduled_task_completions_scheduled_task_id_scheduled_tasks_id_fk" FOREIGN KEY ("scheduled_task_id") REFERENCES "public"."scheduled_tasks"("id") ON DELETE cascade ON UPDATE no action;--> statement-breakpoint
ALTER TABLE "scheduled_tasks" ADD CONSTRAINT "scheduled_tasks_user_id_users_id_fk" FOREIGN KEY ("user_id") REFERENCES "public"."users"("id") ON DELETE cascade ON UPDATE no action;--> statement-breakpoint
CREATE INDEX "scheduled_task_completions_task_id_date_idx" ON "scheduled_task_completions" USING btree ("scheduled_task_id","date");--> statement-breakpoint
CREATE INDEX "scheduled_task_completions_user_id_idx" ON "scheduled_task_completions" USING btree ("user_id");--> statement-breakpoint
CREATE INDEX "scheduled_tasks_user_id_idx" ON "scheduled_tasks" USING btree ("user_id");--> statement-breakpoint
CREATE UNIQUE INDEX "scheduled_tasks_user_id_built_in_idx" ON "scheduled_tasks" USING btree ("user_id") WHERE "scheduled_tasks"."built_in";