use crate::domain::{Action, Plan};
use crate::workspace::charter::MarkdownCharter;
use std::path::{Path, PathBuf};

/// Slug a user-facing value into the canonical directory/file form used by ClearHead.
///
/// This intentionally preserves the historical policy: lowercase Unicode,
/// replace spaces with `-`, and replace `&` with `and`. It does not perform
/// broad punctuation stripping because existing workspace paths and imported
/// iCalendar UIDs depend on byte-for-byte stability.
pub fn slugify(value: &str) -> String {
    value.to_lowercase().replace(' ', "-").replace('&', "and")
}

/// File name for a plan's `.ics` mirror.
///
/// Uses `Plan.external_id` when present (the stable iCalendar UID), otherwise the
/// plan's own id. Matches the CLI's historical `<uid>.ics` naming.
pub fn plan_file_name(plan: &Plan) -> String {
    let uid = plan
        .external_id
        .clone()
        .unwrap_or_else(|| plan.id.to_string());
    format!("{}.ics", slugify(&uid))
}

/// Absolute output path for a plan's `.ics` file under `plans_root`; `None`
/// when the charter owns no collection.
pub fn plan_output_path(
    plans_root: &Path,
    charter: &MarkdownCharter,
    plan: &Plan,
) -> Option<PathBuf> {
    let collection = charter.plans_dir.as_ref()?;
    Some(plans_root.join(collection).join(plan_file_name(plan)))
}

/// Absolute output path for a standalone action's mirrored `.ics` file.
///
/// The mirror is keyed by the action's id (`UID == action.id`), one event per
/// file, in its charter's collection; `None` when the charter owns none.
pub fn action_mirror_path(
    plans_root: &Path,
    charter: &MarkdownCharter,
    action: &Action,
) -> Option<PathBuf> {
    let collection = charter.plans_dir.as_ref()?;
    Some(
        plans_root
            .join(collection)
            .join(format!("{}.ics", slugify(&action.id.to_string()))),
    )
}

/// The collection directory named by an `.ics` path relative to `plans_root`
/// (`<collection>/<resource>.ics`); `None` for any other shape.
pub fn plan_collection_name(relative_path: &Path) -> Option<String> {
    plan_charter_slug(relative_path)
}

/// Extract the charter slug from a path relative to `plans_root`.
///
/// Valid forms:
/// - `<slug>/<uid>.ics` → returns `<slug>`
///
/// Returns `None` for paths that don't match the expected depth.
fn plan_charter_slug(relative_path: &Path) -> Option<String> {
    let mut components = relative_path.components();

    let first = components.next()?;
    let std::path::Component::Normal(first_os) = first else {
        return None;
    };
    let first_str = first_os.to_str()?;

    match components.next() {
        None => {
            // Single component — must be a .ics file directly in plans_root (invalid layout)
            None
        }
        Some(second) => {
            let std::path::Component::Normal(second_os) = second else {
                return None;
            };
            let second_str = second_os.to_str()?;
            // Exactly two components and last one is an .ics file
            if !second_str.ends_with(".ics") || components.next().is_some() {
                return None;
            }
            Some(first_str.to_string())
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::workspace::charter::implicit_charter;

    #[test]
    fn canonical_slug_policy_is_stable() {
        assert_eq!(slugify("Team & Operations"), "team-and-operations");
        assert_eq!(slugify("Already--Slugged"), "already--slugged");
        assert_eq!(slugify("release@example.com"), "release@example.com");
    }

    #[test]
    fn canonical_plan_paths_cover_uid_and_charter_policy() {
        let plan = Plan {
            external_id: Some("Weekly Review & Notes".to_string()),
            ..Default::default()
        };
        assert_eq!(plan_file_name(&plan), "weekly-review-and-notes.ics");

        let mut charter = MarkdownCharter::from(implicit_charter("Team & Ops"));
        assert_eq!(plan_output_path(Path::new("/plans"), &charter, &plan), None);

        charter.plans_dir = Some(PathBuf::from("01951111-0000-7000-8000-000000000001"));
        assert_eq!(
            plan_output_path(Path::new("/plans"), &charter, &plan),
            Some(PathBuf::from(
                "/plans/01951111-0000-7000-8000-000000000001/weekly-review-and-notes.ics"
            ))
        );
    }

    #[test]
    fn a_resource_names_its_collection_directory() {
        assert_eq!(
            plan_collection_name(Path::new("01951111-0000-7000-8000-000000000001/weekly.ics")),
            Some("01951111-0000-7000-8000-000000000001".into())
        );
        assert_eq!(
            plan_collection_name(Path::new("work/feature/deploy.ics")),
            None
        );
        assert_eq!(plan_collection_name(Path::new("inbox")), None);
    }
}
