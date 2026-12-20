use nat20_core::persistence::saves::is_valid_name;

const DEFAULT_LOG_LEVEL: &str = "info";
const DEFAULT_PROFILE: &str = "default";
const USAGE: &str = "Usage: nat20_gui [log level] [--profile <name>]";

/// What the program was started with
#[derive(Debug, PartialEq, Eq)]
pub struct Args {
    pub log_level: String,
    pub profile: String,
}

impl Args {
    /// Without the name of the program. The error is for the player.
    pub fn parse(args: impl IntoIterator<Item = String>) -> Result<Self, String> {
        let mut args = args.into_iter();
        let mut log_level = None;
        let mut profile = None;

        while let Some(arg) = args.next() {
            if arg == "--profile" && profile.is_none() {
                let name = args
                    .next()
                    .filter(|name| is_valid_name(name))
                    .ok_or(format!(
                        "--profile needs a name that can be used as a file name\n{USAGE}"
                    ))?;
                profile = Some(name);
            } else if !arg.starts_with('-') && log_level.is_none() {
                log_level = Some(arg);
            } else {
                return Err(format!("Unexpected argument {arg:?}\n{USAGE}"));
            }
        }

        Ok(Self {
            log_level: log_level.unwrap_or(DEFAULT_LOG_LEVEL.to_string()),
            profile: profile.unwrap_or(DEFAULT_PROFILE.to_string()),
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn parse(args: &[&str]) -> Result<Args, String> {
        Args::parse(args.iter().map(|arg| arg.to_string()))
    }

    #[test]
    fn log_level_and_profile_are_both_optional() {
        for (args, log_level, profile) in [
            (&[][..], DEFAULT_LOG_LEVEL, DEFAULT_PROFILE),
            (&["debug"], "debug", DEFAULT_PROFILE),
            (&["--profile", "guest"], DEFAULT_LOG_LEVEL, "guest"),
            (&["debug", "--profile", "guest"], "debug", "guest"),
            (&["--profile", "guest", "debug"], "debug", "guest"),
        ] {
            let expected = Args {
                log_level: log_level.to_string(),
                profile: profile.to_string(),
            };
            assert_eq!(parse(args), Ok(expected), "{args:?}");
        }
    }

    #[test]
    fn mistakes_are_errors() {
        for args in [
            &["--profile"][..],
            &["--profile", "../guest"],
            &["--profil", "guest"],
            &["debug", "info"],
        ] {
            assert!(parse(args).is_err(), "{args:?}");
        }
    }
}
