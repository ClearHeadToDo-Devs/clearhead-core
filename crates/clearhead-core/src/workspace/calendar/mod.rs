//! The calendar projection: the bridge between ClearHead actions and the
//! plans vdir of `.ics` plans.
//!
//! Everything here is about that one boundary — parsing and emitting `.ics`,
//! expanding recurring plans into actions, locating plan files on disk, and
//! reconciling an action's schedule against its calendar event:
//!
//! - [`ics`] — parse and emit Plan and Action VTODO projections.
//! - [`expand`] — expand a recurring plan into concrete actions.
//! - [`plans`] — discover `.ics` plan files under a plans root.
//! - [`reconcile`] — the three-way (action / merge-base / `.ics`) sync decision.

pub mod expand;
pub mod habit_adoption;
mod habit_fields;
pub mod habit_occurrences;
pub mod habit_projection;
pub mod habit_series;
mod habit_time;
pub mod ics;
mod ics_write;
pub mod plans;
pub mod reconcile;
pub mod sync_store;

pub use expand::render_occurrences;
pub use ics::{
    ICSPlan, OccurrenceActionFields, OccurrenceOp, OccurrenceOverride, PlanActionProjection,
    PlanTaskFields, action_to_vtodo, actions_to_icalendar, canonical_occurrence_key,
    occurrence_action_id, plan_to_vevent, plan_to_vtodo, plans_to_icalendar,
    plans_to_icalendar_with_component, render_master_rollforward, render_occurrence_action,
    render_occurrence_deviation, render_plan_resource_with_component,
};
pub use plans::{
    action_mirror_path, charter_plans_dir_relative, infer_plan_charter_name, infer_plan_parent,
    plan_file_name, plan_output_path, slugify,
};
pub use reconcile::{
    AppliedSync, CalendarSyncPreparationInput, OutcomeKind, Reconcile, SyncActionResourceState,
    SyncCodecMigration, SyncConflictChoice, SyncConflictResolution, SyncEntry, SyncField,
    SyncImport, SyncLifecycleEntry, SyncLifecycleKind, SyncMirrorResourceState, SyncPlanLink,
    SyncPlanTemplate, SyncPlanUnlink, SyncReport, SyncTally, plan_one_off_sync,
    plan_recurring_occurrence_sync, prepare_sync, reconcile, sync_import_actions_file,
};
pub use sync_store::{PlansSyncStore, decode_plans_sync_store, encode_plans_sync_store};
