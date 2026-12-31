//! Per-charter `.<charter>.json` sidecar for machine-oriented metadata.
//!
//! Hidden JSON files that live alongside `.actions` files, holding data
//! that tooling needs but humans don't want cluttering the DSL:
//! created timestamps, recurring Plan linkage, etc.

use super::store::WorkspaceError;
use chrono::{DateTime, Local};
use serde::{Deserialize, Serialize};
use std::collections::BTreeMap;
use std::path::{Path, PathBuf};

/// The published contract for this file's shape. Stamped into every sidecar
/// on render (see [`render_sidecar`]) so the file is self-describing and editors
/// validate on write — the same declarative-filesystem theme as recording
/// `charter.id`. The URL targets the published specification release adopted
/// by this Core revision.
pub const CHARTER_METADATA_SCHEMA_URL: &str =
    "https://clearhead.dev/schemas/v0.16.0/charter_metadata.schema.json";

/// Root of the per-charter sidecar JSON (`.<charter>.json`).
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct CharterMetadata {
    /// Schema contract pointer. Always overwritten with [`CHARTER_METADATA_SCHEMA_URL`]
    /// by `render_sidecar` regardless of what a file previously carried, the same
    /// self-healing treatment the `acts` → `actions` key rename got.
    #[serde(rename = "$schema", default, skip_serializing_if = "Option::is_none")]
    pub schema: Option<String>,
    /// Charter-level metadata (creation timestamp).
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub charter: Option<CharterMeta>,
    /// Per-action metadata keyed by UUID string.
    ///
    /// A `BTreeMap` so the committed JSON serializes in a stable key order —
    /// a `HashMap` reshuffles on every save and turns each write into diff
    /// noise, which defeats the sidecar's job as a plaintext audit surface.
    ///
    /// `alias = "acts"` reads pre-rename sidecars written under the old key;
    /// every write always emits `actions`, so files migrate to the new key
    /// the next time anything touches them.
    #[serde(default, skip_serializing_if = "BTreeMap::is_empty", alias = "acts")]
    pub actions: BTreeMap<String, ActionMeta>,
    /// Append-only logs for any entity, independent of its lifecycle state.
    #[serde(default, skip_serializing_if = "BTreeMap::is_empty")]
    pub notes: BTreeMap<String, Vec<Note>>,
    #[serde(flatten)]
    pub extra: BTreeMap<String, serde_json::Value>,
}

/// One note. Readers accept legacy entries without an author and preserve
/// hand-authored extension fields. Read views sort by instant, stably for ties;
/// storage order is never rewritten merely to read it.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct Note {
    #[serde(deserialize_with = "deserialize_note_instant")]
    pub at: DateTime<chrono::FixedOffset>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub by: Option<String>,
    pub text: String,
    #[serde(flatten)]
    pub extra: BTreeMap<String, serde_json::Value>,
}

/// A note's `at` as the sidecar accepts it: RFC 3339, a minute-precision
/// date-time with offset, or a bare date read as midnight UTC (charters.md).
pub fn parse_note_instant(text: &str) -> Result<DateTime<chrono::FixedOffset>, chrono::ParseError> {
    DateTime::parse_from_rfc3339(text)
        .or_else(|_| DateTime::parse_from_str(text, "%Y-%m-%dT%H:%M%#z"))
        .or_else(|_| {
            chrono::NaiveDate::parse_from_str(text, "%Y-%m-%d")
                .map(|date| date.and_hms_opt(0, 0, 0).unwrap().and_utc().fixed_offset())
        })
}

fn deserialize_note_instant<'de, D: serde::Deserializer<'de>>(
    deserializer: D,
) -> Result<DateTime<chrono::FixedOffset>, D::Error> {
    let text = String::deserialize(deserializer)?;
    parse_note_instant(&text).map_err(serde::de::Error::custom)
}

/// Append without imposing any lifecycle restriction on the entity. A note
/// dated before the latest one goes after the last note at or before its
/// instant, so the array stays in time order (charters.md).
pub fn append_note(metadata: &mut CharterMetadata, entity: uuid::Uuid, note: Note) {
    let notes = metadata.notes.entry(entity.to_string()).or_default();
    let at = notes.partition_point(|existing| existing.at <= note.at);
    notes.insert(at, note);
}

/// Read notes for a given entity from a single sidecar
pub fn notes_for(metadata: &CharterMetadata, entity: uuid::Uuid) -> &[Note] {
    metadata
        .notes
        .get(&entity.to_string())
        .map(Vec::as_slice)
        .unwrap_or(&[])
}

/// Notes as Markdown for editors: a heading with the date and author of each
/// note, then its text. Dates are absolute, since a card can stay on screen.
pub fn notes_markdown(notes: &[Note]) -> String {
    notes
        .iter()
        .map(|note| {
            let at = note
                .at
                .with_timezone(&chrono::Utc)
                .format("%Y-%m-%d %H:%M UTC");
            let by = note.by.as_deref().unwrap_or("unknown");
            format!("### {at} by {by}\n\n{}", note.text.trim_end())
        })
        .collect::<Vec<_>>()
        .join("\n\n")
}

/// One entity's notes across sidecars, sorted by `at`; ties keep input order.
pub fn notes_across<'a>(
    sidecars: impl IntoIterator<Item = &'a CharterMetadata>,
    entity: uuid::Uuid,
) -> Vec<Note> {
    let mut notes: Vec<Note> = sidecars
        .into_iter()
        .flat_map(|metadata| notes_for(metadata, entity))
        .cloned()
        .collect();
    notes.sort_by_key(|note| note.at);
    notes
}

/// Charter-level sidecar metadata.
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct CharterMeta {
    /// The charter's identity, recorded so the sidecar can re-join its charter
    /// by id rather than by file path — self-identifying, and move-safe even for
    /// a charter with no actions to match on. A *reference*: the charter's own
    /// declaration (frontmatter `id`, or the file itself for an action-only
    /// charter) stays authoritative and doctor verifies agreement.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub id: Option<uuid::Uuid>,
    /// When this charter was first created by tooling.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub created: Option<DateTime<Local>>,
    #[serde(flatten)]
    pub extra: BTreeMap<String, serde_json::Value>,
}

/// Per-action sidecar metadata.
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct ActionMeta {
    /// When this action was first created by tooling.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub created: Option<DateTime<Local>>,
    /// Durable semantic link to the iCalendar Plan this Action realizes.
    ///
    /// Unlike merge bases in the machine-local projection store, this relation
    /// survives projection resets and arbitrary calendar-created UIDs. A
    /// one-off Plan has no occurrence key; a recurring instance records its
    /// immutable canonical slot.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub plan: Option<ActionPlanLink>,
    /// Native Habit lineage, or the legacy snapshot from closing a Plan token.
    ///
    /// Resolution replaces the occurrence's live [`plan`](Self::plan) link with
    /// this snapshot, so an entry carries one form or the other. The fact must be
    /// self-contained: future plan edits/deletion must not change what this
    /// completed instance realized.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub occurrence: Option<OccurrenceLineage>,
    #[serde(flatten)]
    pub extra: BTreeMap<String, serde_json::Value>,
}

/// Link from one Action to the Plan or recurring Plan occurrence it realizes.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct ActionPlanLink {
    /// Interoperable RFC 5545 UID. It may be arbitrary text when authored by a
    /// calendar client and therefore must not be parsed as an Action UUID.
    pub uid: String,
    /// Canonical RECURRENCE-ID slot for recurring realizations. Omitted for a
    /// one-off Plan.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub occurrence_key: Option<String>,
    #[serde(flatten)]
    pub extra: BTreeMap<String, serde_json::Value>,
}

/// `habit_id` is native identity; legacy snapshots used `plan_id` instead.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
#[serde(untagged)]
pub enum OccurrenceLineage {
    Native(crate::domain::NativeOccurrence),
    Legacy(OccurrenceSnapshot),
}

/// Legacy lineage captured when a materialized Plan token closes.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct OccurrenceSnapshot {
    pub plan_id: uuid::Uuid,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub plan_uid: Option<String>,
    pub occurrence_key: String,
    pub plan_title: String,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub scheduled_at: Option<DateTime<Local>>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub rrule: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub template: Option<String>,
    #[serde(flatten)]
    pub extra: BTreeMap<String, serde_json::Value>,
}

/// Derive the sidecar path from an `.actions` file path.
///
/// - `inbox.actions`                → `.inbox.json`
/// - `health.actions`               → `.health.json`
/// - `work/next.actions`            → `work/.next.json`
/// - `work/feature/next.actions`    → `work/feature/.next.json`
pub fn sidecar_path(actions_path: &Path) -> PathBuf {
    let anchor = match crate::workspace::action_files::classify_action_file(actions_path) {
        Some((_, crate::workspace::action_files::ActionFileRole::Habits)) => {
            crate::workspace::action_files::actions_anchor(actions_path)
        }
        _ => None,
    };
    let actions_path = anchor.as_deref().unwrap_or(actions_path);
    let stem = actions_path
        .file_stem()
        .and_then(|s| s.to_str())
        .unwrap_or("unknown");
    let dir = actions_path.parent().unwrap_or(Path::new(""));
    dir.join(format!(".{}.json", stem))
}

/// Parse sidecar bytes already supplied by a host.
pub fn parse_sidecar(content: &str) -> Result<CharterMetadata, WorkspaceError> {
    serde_json::from_str(content).map_err(|e| WorkspaceError::Parse(format!("sidecar: {e}")))
}

/// Hydrate actions with metadata from the sidecar.
///
/// For each action, if the sidecar has a matching entry (by UUID string key),
/// fills in `created_at` where the action doesn't already have it (DSL values
/// are authoritative).
pub fn hydrate_actions(
    actions: &mut [crate::workspace::actions::repository::SourcedAction],
    metadata: &CharterMetadata,
) {
    hydrate_actions_map(actions, &metadata.actions);
}

/// Hydrate actions from a bare `uuid -> ActionMeta` map.
///
/// The loader passes a *union* of every sidecar in the workspace here, not just
/// the charter's own file. Metadata is keyed by action UUID, so an entry reaches
/// its action wherever the line now lives — even if the sidecar was orphaned by
/// a moved or renamed `.actions` file. Location is storage, not identity.
pub fn hydrate_actions_map(
    actions: &mut [crate::workspace::actions::repository::SourcedAction],
    actions_meta: &BTreeMap<String, ActionMeta>,
) {
    for sa in actions.iter_mut() {
        let action = &mut sa.action;
        let key = action
            .plan_id
            .map(|id| id.to_string())
            .unwrap_or_else(|| action.id.to_string());
        if let Some(OccurrenceLineage::Native(occurrence)) = actions_meta
            .get(&action.id.to_string())
            .and_then(|meta| meta.occurrence.as_ref())
        {
            action.native_occurrence = Some(occurrence.clone());
        }
        if let Some(meta) = actions_meta.get(&key) {
            if action.created_at.is_none() {
                action.created_at = meta.created.map(crate::domain::time::Bound::minute);
            }
            if action.plan_id.is_none()
                && let Some(link) = &meta.plan
            {
                action.plan_id = Some(crate::workspace::calendar::ics::plan_id_from_ics_uid(
                    &link.uid,
                ));
                action.external_occurrence_key = link.occurrence_key.clone();
            }
        }
    }
}

/// Purely add missing action creation metadata.
pub fn stamp_metadata_entries(
    metadata: &mut CharterMetadata,
    actions: &[crate::domain::Action],
    observed_at: DateTime<Local>,
) {
    for action in actions {
        let key = action.id.to_string();
        metadata.actions.entry(key).or_insert_with(|| ActionMeta {
            created: Some(created_from_uuid(action.id).unwrap_or(observed_at)),
            ..Default::default()
        });
    }
}

/// Record a charter identity without overwriting an already frozen id.
/// Returns whether the metadata changed.
pub fn record_charter_id(metadata: &mut CharterMetadata, charter_id: uuid::Uuid) -> bool {
    let charter = metadata.charter.get_or_insert_with(CharterMeta::default);
    if charter.id.is_some() {
        return false;
    }
    charter.id = Some(charter_id);
    true
}

/// Extract the creation timestamp embedded in a UUIDv7.
///
/// Only v7 carries a timestamp in its high bits. For any other version — a
/// hand- or agent-authored v4 `#id`, say — those bits are random and would
/// decode to a nonsense far-future date, so we return `None` and let the
/// caller fall back to the wall clock ("the date we first saw it").
fn created_from_uuid(id: uuid::Uuid) -> Option<DateTime<Local>> {
    if id.get_version_num() != 7 {
        return None;
    }
    let timestamp_ms = (id.as_u128() >> 80) as i64;
    DateTime::from_timestamp(
        timestamp_ms / 1000,
        ((timestamp_ms % 1000) * 1_000_000) as u32,
    )
    .map(|dt| dt.into())
}

/// Serialize sidecar metadata to its canonical on-disk JSON, schema-stamped.
///
/// Always stamps `$schema` to [`CHARTER_METADATA_SCHEMA_URL`], overwriting
/// whatever value (or absence) the in-memory metadata carried in. The native
/// adapter's `write_sidecar` and the durable `delete` verb both go through these
/// exact bytes: delete stages the pruned sidecar through the journaled mutation
/// batch rather than writing it directly.
pub fn render_sidecar(metadata: &CharterMetadata) -> Result<String, WorkspaceError> {
    let mut metadata = metadata.clone();
    metadata.schema = Some(CHARTER_METADATA_SCHEMA_URL.to_string());
    serde_json::to_string_pretty(&metadata)
        .map(|mut json| {
            json.push('\n');
            json
        })
        .map_err(|e| WorkspaceError::Parse(e.to_string()))
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::path::Path;

    // ===== Path derivation =====

    #[test]
    fn sidecar_path_simple_charter() {
        let path = sidecar_path(Path::new("inbox.actions"));
        assert_eq!(path, PathBuf::from(".inbox.json"));
    }

    #[test]
    fn sidecar_path_named_charter() {
        let path = sidecar_path(Path::new("health.actions"));
        assert_eq!(path, PathBuf::from(".health.json"));
    }

    #[test]
    fn sidecar_path_directory_form() {
        let path = sidecar_path(Path::new("work/next.actions"));
        assert_eq!(path, PathBuf::from("work/.next.json"));
    }

    #[test]
    fn sidecar_path_nested_charter() {
        let path = sidecar_path(Path::new("work/feature/next.actions"));
        assert_eq!(path, PathBuf::from("work/feature/.next.json"));
    }

    #[test]
    fn sidecar_path_non_next_in_directory() {
        let path = sidecar_path(Path::new("work/bugs.actions"));
        assert_eq!(path, PathBuf::from("work/.bugs.json"));
    }

    // ===== Roundtrip serialization =====

    #[test]
    fn empty_metadata_roundtrips() {
        let meta = CharterMetadata::default();
        let json = serde_json::to_string(&meta).unwrap();
        let parsed: CharterMetadata = serde_json::from_str(&json).unwrap();
        assert!(parsed.charter.is_none());
        assert!(parsed.actions.is_empty());
    }

    #[test]
    fn metadata_with_action_roundtrips() {
        let mut meta = CharterMetadata::default();
        meta.actions.insert(
            "019dad29-c05d-7781-a92c-40d71adfb88e".to_string(),
            ActionMeta {
                created: Some(Local::now()),
                ..Default::default()
            },
        );
        let json = serde_json::to_string_pretty(&meta).unwrap();
        let parsed: CharterMetadata = serde_json::from_str(&json).unwrap();
        assert_eq!(parsed.actions.len(), 1);
        let action = &parsed.actions["019dad29-c05d-7781-a92c-40d71adfb88e"];
        assert!(action.created.is_some());
    }

    #[test]
    fn action_plan_link_roundtrips_arbitrary_uid_and_occurrence_key() {
        let mut meta = CharterMetadata::default();
        meta.actions.insert(
            "019dad29-c05d-7781-a92c-40d71adfb88e".to_string(),
            ActionMeta {
                plan: Some(ActionPlanLink {
                    uid: "foreign-plan@example.test".to_string(),
                    occurrence_key: Some("20260825T160000Z".to_string()),
                    extra: Default::default(),
                }),
                ..Default::default()
            },
        );

        let json = render_sidecar(&meta).unwrap();
        let parsed = parse_sidecar(&json).unwrap();
        assert_eq!(
            parsed.actions["019dad29-c05d-7781-a92c-40d71adfb88e"]
                .plan
                .as_ref()
                .unwrap(),
            &ActionPlanLink {
                uid: "foreign-plan@example.test".to_string(),
                occurrence_key: Some("20260825T160000Z".to_string()),
                extra: Default::default(),
            }
        );
    }

    #[test]
    fn metadata_with_charter_roundtrips() {
        let charter_id = uuid::Uuid::new_v4();
        let meta = CharterMetadata {
            charter: Some(CharterMeta {
                id: Some(charter_id),
                created: Some(Local::now()),
                extra: Default::default(),
            }),
            ..Default::default()
        };
        let json = serde_json::to_string_pretty(&meta).unwrap();
        let parsed: CharterMetadata = serde_json::from_str(&json).unwrap();
        assert_eq!(parsed.charter.and_then(|c| c.id), Some(charter_id));
    }

    #[test]
    fn deserialize_ignores_unknown_fields() {
        let json = r#"{
            "actions": {
                "some-id": {
                    "created": "2026-04-20T16:11:00-05:00",
                    "custom_tool_field": "should not break"
                }
            },
            "unknown_section": { "whatever": true }
        }"#;
        let parsed: CharterMetadata = serde_json::from_str(json).unwrap();
        assert_eq!(parsed.actions.len(), 1);
    }

    #[test]
    fn empty_json_object_parses() {
        let parsed: CharterMetadata = serde_json::from_str("{}").unwrap();
        assert!(parsed.charter.is_none());
        assert!(parsed.actions.is_empty());
    }

    // ===== Backward compatibility: pre-rename "acts" key =====

    #[test]
    fn deserialize_accepts_legacy_acts_key() {
        // Sidecars written before the acts -> actions rename still deserialize —
        // #[serde(alias = "acts")] on `CharterMetadata::actions` reads the old key.
        let json = r#"{"acts": {"legacy-id": {"created": "2026-04-20T16:11:00-05:00"}}}"#;
        let parsed: CharterMetadata = serde_json::from_str(json).unwrap();
        assert_eq!(parsed.actions.len(), 1);
        assert!(parsed.actions.contains_key("legacy-id"));
    }

    #[test]
    fn legacy_acts_key_is_rewritten_as_actions_on_save() {
        // Parsing an old-format sidecar and rendering it back migrates the key —
        // this is the self-healing half of the migration (no explicit tool needed).
        let meta =
            parse_sidecar(r#"{"acts": {"legacy-id": {"created": "2026-04-20T16:11:00-05:00"}}}"#)
                .unwrap();
        let rewritten = render_sidecar(&meta).unwrap();
        assert!(rewritten.contains("\"actions\""));
        assert!(!rewritten.contains("\"acts\""));
    }

    // ===== Hydration =====

    fn make_sourced(
        action: crate::domain::Action,
    ) -> crate::workspace::actions::repository::SourcedAction {
        use crate::workspace::actions::repository::SourcedAction;
        SourcedAction {
            action,
            source_metadata: None,
        }
    }

    #[test]
    fn hydrate_fills_created_at_from_sidecar() {
        use crate::domain::Action;
        use uuid::Uuid;

        let id = Uuid::now_v7();
        let created = Local::now();
        let mut actions = vec![make_sourced(Action {
            id,
            ..Default::default()
        })];
        let mut meta = CharterMetadata::default();
        meta.actions.insert(
            id.to_string(),
            ActionMeta {
                created: Some(created),
                ..Default::default()
            },
        );

        hydrate_actions(&mut actions, &meta);
        assert_eq!(
            actions[0].action.created_at,
            Some(crate::domain::time::Bound::minute(created))
        );
    }

    #[test]
    fn hydrate_restores_durable_plan_relation() {
        use crate::domain::Action;
        use uuid::Uuid;

        let id = Uuid::now_v7();
        let uid = "foreign-plan@example.com";
        let occurrence_key = "20260830T140000Z";
        let mut actions = vec![make_sourced(Action {
            id,
            ..Default::default()
        })];
        let mut meta = CharterMetadata::default();
        meta.actions.insert(
            id.to_string(),
            ActionMeta {
                plan: Some(ActionPlanLink {
                    uid: uid.into(),
                    occurrence_key: Some(occurrence_key.into()),
                    extra: Default::default(),
                }),
                ..Default::default()
            },
        );

        hydrate_actions(&mut actions, &meta);
        assert_eq!(
            actions[0].action.plan_id,
            Some(crate::workspace::calendar::ics::plan_id_from_ics_uid(uid))
        );
        assert_eq!(
            actions[0].action.external_occurrence_key.as_deref(),
            Some(occurrence_key)
        );
    }

    #[test]
    fn hydrate_does_not_overwrite_existing_created_at() {
        use crate::domain::Action;
        use uuid::Uuid;

        let id = Uuid::now_v7();
        let dsl_created = Local::now();
        let sidecar_created = dsl_created - chrono::Duration::hours(1);
        let mut actions = vec![make_sourced(Action {
            id,
            created_at: Some(crate::domain::time::Bound::minute(dsl_created)),
            ..Default::default()
        })];
        let mut meta = CharterMetadata::default();
        meta.actions.insert(
            id.to_string(),
            ActionMeta {
                created: Some(sidecar_created),
                ..Default::default()
            },
        );

        hydrate_actions(&mut actions, &meta);
        assert_eq!(
            actions[0].action.created_at,
            Some(crate::domain::time::Bound::minute(dsl_created))
        );
    }

    #[test]
    fn hydrate_skips_actions_not_in_sidecar() {
        use crate::domain::Action;
        use uuid::Uuid;

        let mut actions = vec![make_sourced(Action {
            id: Uuid::now_v7(),
            ..Default::default()
        })];
        let meta = CharterMetadata::default();

        hydrate_actions(&mut actions, &meta);
        assert!(actions[0].action.created_at.is_none());
    }

    // ===== created_from_uuid version guard =====

    #[test]
    fn created_from_uuid_reads_v7_timestamp() {
        use uuid::Uuid;
        // A v7 id minted now decodes to ~now (within a second).
        let id = Uuid::now_v7();
        let created = created_from_uuid(id).expect("v7 carries a timestamp");
        assert!((Local::now() - created).num_seconds().abs() < 5);
    }

    #[test]
    fn created_from_uuid_rejects_v4() {
        use uuid::Uuid;
        // v4 high bits are random — decoding them would manufacture a nonsense
        // (often far-future) date, so the guard must return None instead.
        for _ in 0..1000 {
            assert!(created_from_uuid(Uuid::new_v4()).is_none());
        }
    }

    #[test]
    fn stamp_uses_now_for_non_v7_ids() {
        use crate::domain::Action;
        use uuid::Uuid;

        let v4 = Uuid::new_v4();
        let mut meta = CharterMetadata::default();
        stamp_metadata_entries(
            &mut meta,
            &[Action {
                id: v4,
                ..Default::default()
            }],
            Local::now(),
        );

        let created = meta.actions[&v4.to_string()].created.expect("stamped");
        // "The date we saw it", not a decoded far-future date.
        assert!((Local::now() - created).num_seconds().abs() < 5);
    }

    // ===== Schema stamping / render =====

    #[test]
    fn render_sidecar_stamps_schema_pointer() {
        let raw = render_sidecar(&CharterMetadata::default()).unwrap();
        assert!(raw.contains(&format!("\"$schema\": \"{}\"", CHARTER_METADATA_SCHEMA_URL)));

        let loaded = parse_sidecar(&raw).unwrap();
        assert_eq!(loaded.schema.as_deref(), Some(CHARTER_METADATA_SCHEMA_URL));
    }

    #[test]
    fn render_sidecar_overwrites_a_stale_schema_pointer() {
        // A sidecar carrying an old/foreign $schema value gets corrected on render,
        // the same self-healing treatment the acts -> actions rename got.
        let meta = parse_sidecar(r#"{"$schema": "https://example.com/stale.json"}"#).unwrap();
        let reloaded = parse_sidecar(&render_sidecar(&meta).unwrap()).unwrap();
        assert_eq!(
            reloaded.schema.as_deref(),
            Some(CHARTER_METADATA_SCHEMA_URL)
        );
    }

    #[test]
    fn render_and_parse_sidecar_roundtrip() {
        let mut meta = CharterMetadata::default();
        meta.actions.insert(
            "test-uuid".to_string(),
            ActionMeta {
                created: Some(Local::now()),
                ..Default::default()
            },
        );

        let loaded = parse_sidecar(&render_sidecar(&meta).unwrap()).unwrap();
        assert_eq!(loaded.actions.len(), 1);
        assert!(loaded.actions.contains_key("test-uuid"));
    }

    // ===== Notes =====

    fn note(text: &str, at: &str) -> Note {
        Note {
            at: DateTime::parse_from_rfc3339(at).unwrap(),
            by: None,
            text: text.into(),
            extra: BTreeMap::new(),
        }
    }

    fn texts(notes: &[Note]) -> Vec<&str> {
        notes.iter().map(|note| note.text.as_str()).collect()
    }

    #[test]
    fn notes_for_reads_appends_in_order() {
        let entity = uuid::Uuid::now_v7();
        let mut metadata = CharterMetadata::default();
        append_note(&mut metadata, entity, note("first", "2026-11-20T10:00:00Z"));
        append_note(
            &mut metadata,
            entity,
            note("second", "2026-11-20T11:00:00Z"),
        );
        assert_eq!(texts(notes_for(&metadata, entity)), ["first", "second"]);
    }

    #[test]
    fn a_backdated_note_is_stored_in_time_order() {
        let entity = uuid::Uuid::now_v7();
        let mut metadata = CharterMetadata::default();
        append_note(&mut metadata, entity, note("noon", "2026-11-20T12:00:00Z"));
        append_note(&mut metadata, entity, note("ten", "2026-11-20T10:00:00Z"));
        append_note(
            &mut metadata,
            entity,
            note("also noon", "2026-11-20T12:00:00Z"),
        );
        assert_eq!(
            texts(notes_for(&metadata, entity)),
            ["ten", "noon", "also noon"]
        );
    }

    #[test]
    fn a_bare_date_is_midnight_utc() {
        assert_eq!(
            parse_note_instant("2026-09-17").unwrap(),
            DateTime::parse_from_rfc3339("2026-09-17T00:00:00Z").unwrap()
        );
        assert!(parse_note_instant("2026-09-17T10:00").is_err());
    }

    #[test]
    fn notes_for_unknown_entity_is_empty() {
        let mut metadata = CharterMetadata::default();
        append_note(
            &mut metadata,
            uuid::Uuid::now_v7(),
            note("other", "2026-11-20T10:00:00Z"),
        );
        assert!(notes_for(&metadata, uuid::Uuid::now_v7()).is_empty());
    }

    #[test]
    fn notes_markdown_heads_each_note_and_keeps_its_text_whole() {
        let signed = Note {
            by: Some("agent:claude".into()),
            ..note("Tried:\n\n- one\n- two\n", "2026-11-20T10:00:00-05:00")
        };
        let unsigned = note("later", "2026-11-21T10:00:00Z");
        assert_eq!(
            notes_markdown(&[signed, unsigned]),
            "### 2026-11-20 15:00 UTC by agent:claude\n\nTried:\n\n- one\n- two\n\n\
             ### 2026-11-21 10:00 UTC by unknown\n\nlater"
        );
        assert_eq!(notes_markdown(&[]), "");
    }

    #[test]
    fn notes_across_sorts_by_instant_and_keeps_input_order_on_ties() {
        let entity = uuid::Uuid::now_v7();
        let (mut active, mut archived) = (CharterMetadata::default(), CharterMetadata::default());
        append_note(
            &mut archived,
            entity,
            note("oldest", "2026-11-19T10:00:00Z"),
        );
        append_note(
            &mut active,
            entity,
            note("tie active", "2026-11-20T10:00:00Z"),
        );
        append_note(
            &mut archived,
            entity,
            note("tie archived", "2026-11-20T10:00:00Z"),
        );
        append_note(&mut active, entity, note("newest", "2026-11-21T10:00:00Z"));
        append_note(
            &mut active,
            uuid::Uuid::now_v7(),
            note("someone else", "2026-11-20T12:00:00Z"),
        );
        assert_eq!(
            texts(&notes_across([&active, &archived], entity)),
            ["oldest", "tie active", "tie archived", "newest"]
        );
    }
}
