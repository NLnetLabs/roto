//! Builder for the REPL's built-in commands, the lines that start with `:`
//!
//! ```rust,ignore
//! Commands::new()
//!     .add(
//!         Command::new("type", type_of) // name and handler
//!             .alias("t")               // another exact name
//!             .arg("expr")              // shown as `<expr>`; or `.opt_arg`
//!             .help("Show the type of an expression without running it"),
//!     )
//!     .add(Command::new("reset", reset).exact_only().help("..."))
//! ```

use std::ops::ControlFlow;

use super::{Session, custom_report};
use crate::RotoReport;

/// Command handler
pub(super) type Handler =
    fn(
        &mut CommandCtx<'_, '_>,
        &str,
    ) -> Result<ControlFlow<(), Option<String>>, RotoReport>;

pub(super) struct CommandCtx<'a, 'r> {
    /// REPL session
    pub(super) session: &'a mut Session<'r>,
    /// The registry, for commands that describe the commands
    pub(super) commands: &'a Commands,
}

/// A command: its name, aliases, argument, help text and handler
pub(super) struct Command {
    name: &'static str,
    aliases: Vec<&'static str>,
    arg: Option<Arg>,
    help: &'static str,
    exact_only: bool,
    run: Handler,
}

impl Command {
    /// A command with no aliases, no argument and no help text yet
    ///
    /// # Panics
    ///
    /// On a malformed name (see [`check_word`]).
    #[track_caller]
    pub(super) fn new(name: &'static str, run: Handler) -> Self {
        check_word(name);
        Self {
            name,
            aliases: Vec::new(),
            arg: None,
            help: "",
            exact_only: true,
            run,
        }
    }

    /// Add an alias
    ///
    /// # Panics
    ///
    /// On a malformed alias (see [`check_word`]), or one that is already a
    /// word of this command: its name or an earlier alias.
    #[track_caller]
    pub(super) fn alias(mut self, alias: &'static str) -> Self {
        check_word(alias);
        assert!(
            !self.words().any(|w| w == alias),
            "`{alias}` is already a word of `:{}`",
            self.name
        );
        self.aliases.push(alias);
        self
    }

    /// Set the command's help string
    ///
    /// # Panics
    ///
    /// If `text` is empty or has more than one line.
    #[track_caller]
    pub(super) fn help(mut self, text: &'static str) -> Self {
        assert!(
            !text.is_empty() && !text.contains('\n'),
            "the help for `:{}` must be one non-empty line",
            self.name
        );
        self.help = text;
        self
    }

    /// Required argument, where `name` used in
    /// help and error messages
    #[track_caller]
    pub(super) fn arg(self, name: &'static str) -> Self {
        self.set_arg(Arg {
            name,
            required: true,
        })
    }

    /// Optional argument
    #[track_caller]
    pub(super) fn opt_arg(self, name: &'static str) -> Self {
        self.set_arg(Arg {
            name,
            required: false,
        })
    }

    /// Set the argument
    #[track_caller]
    fn set_arg(mut self, arg: Arg) -> Self {
        assert!(
            self.arg.is_none(),
            "`:{}` already takes an argument",
            self.name
        );
        self.arg = Some(arg);
        self
    }

    /// The words and the argument, as `:help` shows them:
    /// `:help, :? [<command>]`. A required argument has no brackets.
    pub(super) fn usage(&self) -> String {
        let words: Vec<String> =
            self.words().map(|w| format!(":{w}")).collect();
        let words = words.join(", ");
        match self.arg {
            None => words,
            Some(arg) if arg.required => format!("{words} <{}>", arg.name),
            Some(arg) => format!("{words} [<{}>]", arg.name),
        }
    }

    /// The one-line description set by [`Command::help`]
    pub(super) fn help_text(&self) -> &'static str {
        self.help
    }

    /// The name, then the aliases
    fn words(&self) -> impl Iterator<Item = &'static str> {
        std::iter::once(self.name).chain(self.aliases.iter().copied())
    }
}

/// Check that `word` can be a command name or alias
///
/// # Panics
///
/// If `word` is empty, starts with `:` or contains whitespace
#[track_caller]
fn check_word(word: &str) {
    assert!(
        !word.is_empty()
            && !word.starts_with(':')
            && !word.contains(char::is_whitespace),
        "invalid command word `{word}`"
    );
}

/// A command's argument
#[derive(Clone, Copy, Debug)]
struct Arg {
    /// argument's name, for help string
    name: &'static str,
    /// Whether the command refuses to run without it
    required: bool,
}

/// A line that starts with `:`, split by [`split`] into the command word
/// and its argument
#[derive(Clone, Copy, Debug)]
pub(super) struct CommandLine<'a> {
    /// The command name
    pub(super) word: &'a str,
    /// The rest of the line after the command name
    pub(super) arg: &'a str,
}

/// Split `line` if it is a builtin, or return `None` in other case
pub(super) fn split(line: &str) -> Option<CommandLine<'_>> {
    let rest = line.trim_start().strip_prefix(':')?;
    let (word, arg) =
        rest.split_once(char::is_whitespace).unwrap_or((rest, ""));
    Some(CommandLine {
        word,
        arg: arg.trim(),
    })
}

/// The commands, in registration order
pub(super) struct Commands {
    list: Vec<Command>,
}

impl Commands {
    pub(super) fn new() -> Self {
        Self { list: Vec::new() }
    }

    /// Register `cmd`
    ///
    /// # Panics
    ///
    /// On a command without a help text, or a word that another command
    /// already has.
    #[track_caller]
    pub(super) fn add(mut self, cmd: Command) -> Self {
        assert!(!cmd.help.is_empty(), "`:{}` has no help text", cmd.name);
        for word in cmd.words() {
            assert!(
                self.find_exact(word).is_none(),
                "command word `{word}` is taken"
            );
        }
        self.list.push(cmd);
        self
    }

    pub(super) fn iter(&self) -> impl Iterator<Item = &Command> {
        self.list.iter()
    }

    /// Find the command that has `word` as its name or as an alias
    fn find_exact(&self, word: &str) -> Option<&Command> {
        self.list.iter().find(|c| c.words().any(|w| w == word))
    }

    /// Match commands whose name (not alias) starts with `prefix`
    pub(super) fn matching<'s>(
        &'s self,
        prefix: &str,
    ) -> impl Iterator<Item = &'s Command> {
        self.list.iter().filter(move |c| c.name.starts_with(prefix))
    }

    /// Find the command that `word` names: an exact name or alias, else the
    /// only command whose name starts with `word`, unless it is `exact_only`
    pub(super) fn resolve(&self, word: &str) -> Result<&Command, RotoReport> {
        if word.is_empty() {
            return Err(custom_report(
                "expected a command after `:`; try `:help`",
            ));
        }
        if let Some(cmd) = self.find_exact(word) {
            return Ok(cmd);
        }
        let found: Vec<&Command> = self.matching(word).collect();
        match found.as_slice() {
            [cmd] if cmd.exact_only => Err(custom_report(format!(
                "`:{word}` would run `:{}`, which must be typed in full",
                cmd.name
            ))),
            [cmd] => Ok(*cmd),
            [] => Err(custom_report(format!(
                "unknown command `:{word}`; try `:help`"
            ))),
            many => {
                let names: Vec<String> =
                    many.iter().map(|c| format!("`:{}`", c.name)).collect();
                Err(custom_report(format!(
                    "`:{word}` is ambiguous: {}",
                    names.join(", ")
                )))
            }
        }
    }

    /// Run the command and pass arguments
    pub(super) fn dispatch(
        &self,
        ctx: &mut CommandCtx<'_, '_>,
        cl: CommandLine<'_>,
    ) -> Result<ControlFlow<(), Option<String>>, RotoReport> {
        let cmd = self.resolve(cl.word)?;
        match (cmd.arg, cl.arg.is_empty()) {
            (None, false) => Err(custom_report(format!(
                "`:{}` takes no argument",
                cmd.name
            ))),
            (Some(arg), true) if arg.required => Err(custom_report(format!(
                "`:{name}` needs an argument: `:{name} <{}>`",
                arg.name,
                name = cmd.name,
            ))),
            _ => (cmd.run)(ctx, cl.arg),
        }
    }
}
