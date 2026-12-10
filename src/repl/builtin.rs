//! The built-in REPL commands and their registration

use std::ops::ControlFlow;

use super::command::{Command, CommandCtx, Commands};
use super::{ReplInput, Session, classify_input, custom_report};
use crate::RotoReport;
use crate::typechecker::scoped_display::TypeDisplay;

/// All built-in commands, in registration order, which is also the order
/// `:help` lists them in
pub(super) fn builtin() -> Commands {
    Commands::new()
        .add(
            Command::new("help", help)
                .alias("?")
                .opt_arg("command")
                .help("List the commands, or describe one"),
        )
        .add(
            Command::new("type", type_of)
                .alias("t")
                .arg("expr")
                .help("Show the type of an expression without running it"),
        )
        .add(
            Command::new("list", list)
                .help("Show the imports, declarations and values"),
        )
        .add(Command::new("reset", reset_session).help(
            "Reset session. Remove all imports, declaration and values",
        ))
        .add(
            Command::new("forget", forget)
                .arg("name")
                .help("Remove a declaration or value from the session"),
        )
        .add(Command::new("quit", quit).alias("q").help("Leave the REPL"))
        .add(Command::new("version", version).help("Show the Roto version"))
}

/// `:help`: list the commands, or describe one
fn help(
    ctx: &mut CommandCtx<'_, '_>,
    arg: &str,
) -> Result<ControlFlow<(), Option<String>>, RotoReport> {
    let text = if arg.is_empty() {
        overview(ctx.commands)
    } else {
        let cmd =
            ctx.commands.resolve(arg.strip_prefix(':').unwrap_or(arg))?;
        format!("{}\n    {}", cmd.usage(), cmd.help_text())
    };
    Ok(ControlFlow::Continue(Some(text)))
}

/// Help for all commands
fn overview(commands: &Commands) -> String {
    let rows: Vec<(String, &str)> = commands
        .iter()
        .map(|c| (c.usage(), c.help_text()))
        .collect();
    let width = rows
        .iter()
        .map(|(usage, _)| usage.chars().count())
        .max()
        .unwrap_or(0);
    let lines: Vec<String> = rows
        .iter()
        .map(|(usage, help)| format!("    {usage:width$}  {help}"))
        .collect();
    format!(" Commands available from prompt:\n\n{}\n", lines.join("\n"))
}

/// `:type`: show the type of an expression without running it
fn type_of(
    ctx: &mut CommandCtx<'_, '_>,
    arg: &str,
) -> Result<ControlFlow<(), Option<String>>, RotoReport> {
    if !matches!(classify_input(arg)?, ReplInput::Expr) {
        return Err(custom_report("`:type` expects an expression"));
    }
    let p = ctx.session.probe(arg)?;
    let ty = p.ty.display(p.checked.main_scope, &p.checked.type_info);
    Ok(ControlFlow::Continue(Some(ty.to_string())))
}

/// `:list`: show the imports, declarations and values, as Roto lines
fn list(
    ctx: &mut CommandCtx<'_, '_>,
    _arg: &str,
) -> Result<ControlFlow<(), Option<String>>, RotoReport> {
    ctx.session.list().map(ControlFlow::Continue)
}

/// `:reset`: reset session - removes imports, declarations and values
fn reset_session(
    ctx: &mut CommandCtx<'_, '_>,
    _arg: &str,
) -> Result<ControlFlow<(), Option<String>>, RotoReport> {
    let rt = ctx.session.rt;
    *ctx.session = Session::new(rt);
    Ok(ControlFlow::Continue(Some("Session reset".into())))
}

/// `:forget`: remove a declaration or value from the session
///
/// Refused while the rest of the session still uses it.
fn forget(
    ctx: &mut CommandCtx<'_, '_>,
    arg: &str,
) -> Result<ControlFlow<(), Option<String>>, RotoReport> {
    ctx.session.forget(arg.into()).map(ControlFlow::Continue)
}

/// `:quit`: leave the REPL
fn quit(
    _ctx: &mut CommandCtx<'_, '_>,
    _arg: &str,
) -> Result<ControlFlow<(), Option<String>>, RotoReport> {
    Ok(ControlFlow::Break(()))
}

/// `:version`: show the Roto version
fn version(
    _ctx: &mut CommandCtx<'_, '_>,
    _arg: &str,
) -> Result<ControlFlow<(), Option<String>>, RotoReport> {
    // Qualified: this handler is called `version` too
    Ok(ControlFlow::Continue(Some(super::version().into())))
}
