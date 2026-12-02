use regex::Regex;
use serde::{Deserialize, Serialize};
use serde_json::Value;

#[derive(Debug, Clone, Default)]
pub struct UrlFilter {
    include: Vec<Regex>,
    exclude: Vec<Regex>,
}

impl UrlFilter {
    pub fn compile(
        include_patterns: &[String],
        exclude_patterns: &[String],
    ) -> Result<Self, String> {
        let mut include = Vec::with_capacity(include_patterns.len());
        for pat in include_patterns {
            let re =
                Regex::new(pat).map_err(|e| format!("invalid --include-url regex {pat:?}: {e}"))?;
            include.push(re);
        }
        let mut exclude = Vec::with_capacity(exclude_patterns.len());
        for pat in exclude_patterns {
            let re =
                Regex::new(pat).map_err(|e| format!("invalid --exclude-url regex {pat:?}: {e}"))?;
            exclude.push(re);
        }
        Ok(Self { include, exclude })
    }

    pub fn is_active(&self) -> bool {
        !self.include.is_empty() || !self.exclude.is_empty()
    }

    pub fn is_allowed(&self, url: &str) -> bool {
        if !self.include.is_empty() && !self.include.iter().any(|re| re.is_match(url)) {
            return false;
        }
        if self.exclude.iter().any(|re| re.is_match(url)) {
            return false;
        }
        true
    }
}

/// CDP `Target.FilterEntry` used in `Target.setDiscoverTargets`, `Target.setAutoAttach`,
/// and `Target.getTargets`.
#[derive(Debug, Clone, Serialize, Deserialize, PartialEq, Eq)]
pub struct TargetFilterEntry {
    #[serde(rename = "type", default)]
    pub target_type: Option<String>,
    #[serde(default)]
    pub exclude: Option<bool>,
}

/// Evaluate a CDP `TargetFilter` (ordered list of `{ type?, exclude? }` entries).
/// First matching entry determines inclusion/exclusion; if no entry matches a non-empty
/// filter list, the target is excluded.
pub fn matches_target_filter(
    filter: Option<&[TargetFilterEntry]>,
    target_type: &str,
    default_auto_attach: bool,
) -> bool {
    match filter {
        None => {
            if default_auto_attach {
                // Chromium default browser-level auto-attach filter excludes
                // "browser" and "tab" wrapper targets unless explicitly requested.
                target_type != "browser" && target_type != "tab"
            } else {
                true
            }
        }
        Some([]) => true,
        Some(entries) => {
            for entry in entries {
                let type_matches = match entry.target_type.as_deref() {
                    None => true,
                    Some(t) => t == target_type,
                };
                if type_matches {
                    return !entry.exclude.unwrap_or(false);
                }
            }
            false
        }
    }
}

pub fn parse_target_filter(params: Option<&Value>) -> Option<Vec<TargetFilterEntry>> {
    let val = params?.get("filter")?;
    serde_json::from_value::<Vec<TargetFilterEntry>>(val.clone()).ok()
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    #[test]
    fn url_filter_include_and_exclude_precedence() {
        let f = UrlFilter::compile(
            &[r"^https://".to_string()],
            &[r"bank\.example\.com".to_string(), r"/secret".to_string()],
        )
        .unwrap();
        assert!(f.is_active());
        assert!(f.is_allowed("https://docs.example.com/guide"));
        assert!(!f.is_allowed("http://docs.example.com/guide"));
        assert!(!f.is_allowed("https://bank.example.com/accounts"));
        assert!(!f.is_allowed("https://docs.example.com/secret/page"));
    }

    #[test]
    fn url_filter_empty_allows_all() {
        let f = UrlFilter::compile(&[], &[]).unwrap();
        assert!(!f.is_active());
        assert!(f.is_allowed("https://anything.test"));
        assert!(f.is_allowed("about:blank"));
    }

    #[test]
    fn url_filter_rejects_bad_regex() {
        assert!(UrlFilter::compile(&[], &["[unclosed".to_string()]).is_err());
        assert!(UrlFilter::compile(&["(unclosed".to_string()], &[]).is_err());
    }

    #[test]
    fn target_filter_first_match_wins() {
        let params = json!({
            "filter": [
                { "type": "browser", "exclude": true },
                { "type": "page", "exclude": false }
            ]
        });
        let filter = parse_target_filter(Some(&params));
        assert!(!matches_target_filter(filter.as_deref(), "browser", true));
        assert!(matches_target_filter(filter.as_deref(), "page", true));
        assert!(!matches_target_filter(filter.as_deref(), "worker", true));

        assert!(!matches_target_filter(None, "browser", true));
        assert!(!matches_target_filter(None, "tab", true));
        assert!(matches_target_filter(None, "page", true));
        assert!(matches_target_filter(None, "browser", false));
    }
}
