// SPDX-License-Identifier: GPL-2.0-only

//! The Stacked Git (StGit) executable, `stg`.
//!
//! StGit is a tool for maintaining a stack of patches on top of a regular Git branch.
//! Patches may be created (`stg new`), pushed (`stg push`), popped (`stg pop`), updated
//! (`stg refresh`, `stg edit`), etc. before transforming them into regular git commits
//! (using `stg commit`).

mod alias;
mod argset;
mod branchloc;
mod cmd;
mod color;
mod ext;
mod hook;
mod patch;
mod signal;
mod stack;
mod stupid;
mod templates;
mod wrap;

use std::{ffi::OsString, fmt::Write as _, io::Write as _, path::PathBuf};

use anyhow::{Context, Result, anyhow};
use bstr::ByteSlice;
use clap::ArgMatches;
use ext::RepositoryExtended;
use stupid::StupidContext;
use termcolor::WriteColor;

use self::cmd::STGIT_COMMANDS;

/// Process exit code for command line parsing errors.
const GENERAL_ERROR: i32 = 1;

/// Process exit code for errors occurring when (sub)command is executing.
const COMMAND_ERROR: i32 = 2;

/// Process exit code for when a command halts due to merge conflicts.
const CONFLICT_ERROR: i32 = 3;

/// Process exit code for when output is cut short by a broken pipe, e.g. with
/// `stg series | head`. Git exits with the same code in this case.
const BROKEN_PIPE_ERROR: i32 = 141;

/// Create base [`clap::Command`] instance.
///
/// The base [`clap::Command`] returned by this function is intended to be supplemented
/// with additional setup.
///
/// The general strategy employed here is to only compose as much of the
/// [`clap::Command`] graph as needed to execute the target subcommand; avoiding the
/// cost of instantiating [`clap::Command`] instances for every StGit subcommand.
fn get_base_command(color_choice: Option<termcolor::ColorChoice>) -> clap::Command {
    let mut command = clap::Command::new("stg")
        .styles(cmd::STYLES)
        .about("Maintain a stack of patches on top of a Git branch.")
        .override_usage(cmd::make_usage(
            "stg",
            &[
                "[OPTIONS] <command> [...]",
                "[OPTIONS] <-h|--help>",
                "--version",
            ],
        ))
        .help_expected(true)
        .max_term_width(88)
        .disable_version_flag(true)
        .arg(
            clap::Arg::new("version")
                .long("version")
                .help("Print version information")
                .action(clap::ArgAction::SetTrue),
        )
        .arg(
            clap::Arg::new("change-dir")
                .short('C')
                .help("Run as if started in <path>")
                .long_help(
                    "Run as if stg was started in '<path>' instead of the current \
                     working directory. When multiple `-C` options are given, each \
                     subsequent non-absolute `-C <path>` is interpreted relative to \
                     the preceding `-C <path>`.\n\
                     \n\
                     This option affects arguments that expect path names or path \
                     specs in that their interpretations of the path names would be \
                     made relative to the working directory caused by the `-C` option.",
                )
                .value_parser(clap::value_parser!(PathBuf))
                .action(clap::ArgAction::Append)
                .allow_hyphen_values(true)
                .value_name("path")
                .value_hint(clap::ValueHint::AnyPath),
        )
        .arg(color::get_color_arg().global(true).display_order(998));

    // Ensure "stg" and not "stg.exe" shows up in usage on Windows.
    command.set_bin_name("stg");

    if let Some(color_choice) = color_choice {
        command.color(color::termcolor_choice_to_clap(color_choice))
    } else {
        command
    }
}

/// Create [`clap::Command`] instance sufficient for finding subcommand candidates.
///
/// By using [`clap::Command::allow_external_subcommands()`], the command line arguments
/// can be quickly parsed just enough to determine whether the user has provided a valid
/// subcommand or alias, but without the cost of instantiating [`clap::Command`]
/// instances for any of subcommands or aliases.
fn get_bootstrap_command(color_choice: Option<termcolor::ColorChoice>) -> clap::Command {
    get_base_command(color_choice)
        .allow_external_subcommands(true)
        .disable_help_flag(true)
        .disable_help_subcommand(true)
        .arg(
            clap::Arg::new("help-option")
                .short('h')
                .long("help")
                .help("Print help information")
                .action(clap::ArgAction::SetTrue),
        )
}

/// Builds on the minimal Command to compose a complete top-level Command instance.
///
/// This fully formed [`clap::Command`] contains sub-[`clap::Command`] instances for
/// every StGit subcommand and alias. This flavor of [`clap::Command`] instance is
/// useful in contexts where the global help needs to be presented to the user; i.e.
/// when `--help` is provided or when the user specifies an invalid subcommand or alias.
pub(crate) fn get_full_command(
    aliases: &alias::Aliases,
    color_choice: Option<termcolor::ColorChoice>,
) -> clap::Command {
    get_base_command(color_choice)
        .subcommand_required(true)
        .arg_required_else_help(true)
        .subcommand_value_name("command")
        .subcommands(STGIT_COMMANDS.iter().map(|command| (command.make)()))
        .subcommands(aliases.values().map(alias::Alias::make))
}

enum Subcommand<'a> {
    Command(&'static cmd::StGitCommand),
    Alias(&'a alias::Alias),
    Help,
}

/// Find a command, alias, or `"help"` matching `sub_name` exactly or, when
/// `infer_commands` is enabled, as an unambiguous prefix.
fn find_subcommand<'a>(
    sub_name: &str,
    aliases: &'a alias::Aliases,
    infer_commands: bool,
) -> Option<Subcommand<'a>> {
    if let Some(command) = STGIT_COMMANDS
        .iter()
        .find(|command| command.name == sub_name)
    {
        return Some(Subcommand::Command(command));
    } else if sub_name == "help" {
        return Some(Subcommand::Help);
    } else if let Some(alias) = aliases.get(sub_name) {
        return Some(Subcommand::Alias(alias));
    } else if !infer_commands {
        return None;
    }

    let mut candidates = STGIT_COMMANDS
        .iter()
        .filter(|command| command.name.starts_with(sub_name))
        .map(Subcommand::Command)
        .chain(
            aliases
                .values()
                .filter(|alias| alias.name.starts_with(sub_name))
                .map(Subcommand::Alias),
        )
        .chain("help".starts_with(sub_name).then_some(Subcommand::Help));

    match (candidates.next(), candidates.next()) {
        (Some(subcommand), None) => Some(subcommand),
        _ => None,
    }
}

/// Main entry point for `stg` executable.
///
/// The name of the game is to dispatch to the appropriate subcommand or alias as
/// quickly as possible.
fn main() -> ! {
    let argv: Vec<OsString> = std::env::args_os().collect();

    // Chicken and egg: the --color option must be parsed from argv in order to setup
    // clap with the desired color choice. So a simple pre-parse is performed just to
    // get the color choice.
    let color_choice = color::parse_color_choice(&argv);

    if let Err(e) = self::signal::setup() {
        exit_with_result(Err(e), color_choice)
    }

    // Avoid the expense of constructing a full-blown clap::Command with all the dozens of
    // subcommands except in the few cases where that is warranted. In most cases, only
    // the Command instance of a single StGit subcommand is required.
    // First, using a minimal top-level Command instance, let clap find anything that looks
    // like a subcommand name (i.e. by using AppSettings::AllowExternalSubcommands).
    if let Ok(matches) = get_bootstrap_command(color_choice).try_get_matches_from(&argv) {
        // N.B. changing directories here, early, affects which aliases will ultimately
        // be found.
        if matches.get_flag("version") {
            execute_command(
                &self::cmd::version::STGIT_COMMAND,
                vec![argv[0].clone(), OsString::from("version")],
                color_choice,
                Some(false),
            )
        } else if let Err(e) = change_directories(&matches) {
            exit_with_result(Err(e), color_choice)
        } else if matches.get_flag("help-option") {
            full_app_help(argv, None, color_choice)
        } else if let Some((sub_name, sub_matches)) = matches.subcommand() {
            // If the name matches any known subcommands, then only the Command for that
            // particular command is constructed and the costs of searching for aliases
            // and constructing all subcommands' Command instances are avoided.
            if let Some(command) = STGIT_COMMANDS
                .iter()
                .find(|command| command.name == sub_name)
            {
                execute_command(command, argv, color_choice, None)
            } else {
                // If the subcommand name does not match a builtin subcommand, the
                // aliases are located, which involves finding the Git repo and parsing
                // the various levels of config files. If the subcommand name matches an
                // alias, or an unambiguous prefix of a subcommand or alias when
                // stgit.infer-commands is enabled, it is executed and the cost of
                // constructing all subcommands' Command instances is still avoided.
                match get_dispatch_config() {
                    Err(e) => exit_with_result(Err(e), color_choice),
                    Ok(DispatchConfig {
                        aliases,
                        infer_commands,
                        repo: maybe_repo,
                    }) => match find_subcommand(sub_name, &aliases, infer_commands) {
                        Some(Subcommand::Command(command)) => {
                            // An inferred command name is spelled out so that clap
                            // need not infer it. Clap's inference would otherwise also
                            // apply to all nested subcommands.
                            let mut argv = argv;
                            spell_out_subcommand(&mut argv, sub_matches, command.name);
                            execute_command(command, argv, color_choice, Some(infer_commands))
                        }
                        Some(Subcommand::Alias(alias)) => {
                            let user_args: Vec<OsString> = sub_matches
                                .get_many::<OsString>("")
                                .map_or_else(Vec::new, |vals| vals.cloned().collect());
                            match alias.kind {
                                alias::AliasKind::Shell => execute_shell_alias(
                                    alias,
                                    user_args,
                                    color_choice,
                                    maybe_repo.as_ref(),
                                ),
                                alias::AliasKind::StGit => execute_stgit_alias(
                                    alias,
                                    &argv[0],
                                    user_args,
                                    color_choice,
                                    &aliases,
                                    infer_commands,
                                ),
                            }
                        }
                        Some(Subcommand::Help) => {
                            // An inferred "help" is spelled out since the full Command
                            // does not infer subcommand names.
                            let mut argv = argv;
                            spell_out_subcommand(&mut argv, sub_matches, "help");
                            full_app_help(argv, Some(aliases), color_choice)
                        }
                        None => {
                            // If no command or alias matches can be determined from the
                            // above process, then a complete clap::Command instance is
                            // constructed with all subcommand Command instances for
                            // each subcommand and alias. The command line is then
                            // re-processed by this full-blown Command instance which is
                            // expected to terminate with an appropriate help message.
                            full_app_help(argv, Some(aliases), color_choice)
                        }
                    },
                }
            }
        } else {
            full_app_help(argv, None, color_choice)
        }
    } else {
        // -C options are not processed in this branch. This is okay because clap's
        // error message will not include aliases (which depend on -C).
        full_app_help(argv, None, color_choice)
    }
}

/// Replace the (possibly abbreviated) external subcommand name in `argv` with `name`.
///
/// The bootstrap Command treats everything after the subcommand name as the external
/// subcommand's arguments, so the name immediately precedes those arguments.
fn spell_out_subcommand(argv: &mut [OsString], sub_matches: &ArgMatches, name: &str) {
    let num_args = sub_matches
        .get_many::<OsString>("")
        .map_or(0, |vals| vals.len());
    let index = argv.len() - 1 - num_args;
    argv[index] = OsString::from(name);
}

/// Exit the program based on the provided [`Result`].
///
/// Error results from conflicts trigger merge conflicts to be printed and an exit code
/// of [`CONFLICT_ERROR`].
fn exit_with_result(result: Result<()>, color_choice: Option<termcolor::ColorChoice>) -> ! {
    let code = match result {
        Ok(()) => 0,
        Err(e) => {
            // A command may use a custom clap error when doing argument validation after
            // calling Command::try_get_matches_from().
            if let Some(clap_err) = e.downcast_ref::<clap::Error>() {
                exit_with_clap_error(clap_err)
            }

            // Like git, exit quietly when the reader of StGit's output went away.
            if is_broken_pipe(&e) {
                std::process::exit(BROKEN_PIPE_ERROR)
            }

            print_error_message(color_choice, &e);

            if let Some(e) = e.downcast_ref::<stack::TransactionError>() {
                match e {
                    stack::TransactionError::TransactionHalt { conflicts, .. } => {
                        if *conflicts {
                            print_merge_conflicts();
                        }
                        CONFLICT_ERROR
                    }
                    stack::TransactionError::CheckoutConflicts(_) => CONFLICT_ERROR,
                }
            } else if let Some(e) = e.downcast_ref::<cmd::Error>() {
                match e {
                    cmd::Error::CausedConflicts(_) => CONFLICT_ERROR,
                    _ => COMMAND_ERROR,
                }
            } else {
                COMMAND_ERROR
            }
        }
    };
    std::process::exit(code)
}

/// Print clap error, which may be help or version information, and exit.
///
/// Help and version information are printed to stdout. Errors are printed to stderr
/// where, as with other messages, failure to print is ignored.
fn exit_with_clap_error(err: &clap::Error) -> ! {
    if err.use_stderr() {
        let _ = err.print();
        std::process::exit(GENERAL_ERROR)
    }
    match err.print() {
        Ok(()) => std::process::exit(0),
        Err(e) if e.kind() == std::io::ErrorKind::BrokenPipe => {
            std::process::exit(BROKEN_PIPE_ERROR)
        }
        Err(e) => panic!("clap could not print help: {e}"),
    }
}

/// Determine whether an error was caused by a broken pipe.
fn is_broken_pipe(err: &anyhow::Error) -> bool {
    err.chain().any(|cause| {
        cause
            .downcast_ref::<std::io::Error>()
            .is_some_and(|e| e.kind() == std::io::ErrorKind::BrokenPipe)
    })
}

/// Change the current directory based on any -C options from the top-level Command
/// matches.
///
/// Each -C path is relative to the prior. Empty paths are allowed, but ignored.
fn change_directories(matches: &ArgMatches) -> Result<()> {
    if let Some(paths) = matches.get_many::<PathBuf>("change-dir") {
        for path in paths.filter(|&p| !p.as_os_str().is_empty()) {
            std::env::set_current_dir(path)
                .with_context(|| format!("cannot change to `{}`", path.to_string_lossy()))?;
        }
    }
    Ok(())
}

/// Display the help for the fully-instantiated top-level [`clap::Command`].
///
/// Process `argv` using full top-level [`clap::Command`] instance with the expectation
/// that `argv` was previously determined to be invalid. The full command can then
/// output a help message with a complete view of all subcommands and aliases, and then
/// terminate to process.
///
/// Subcommand names are not inferred; any inferred name must already be spelled out in
/// `argv`. This ensures clap does not find a viable match where [`find_subcommand()`]
/// did not.
fn full_app_help(
    argv: Vec<OsString>,
    aliases: Option<alias::Aliases>,
    color_choice: Option<termcolor::ColorChoice>,
) -> ! {
    let aliases = if let Some(aliases) = aliases {
        aliases
    } else {
        match get_aliases() {
            Ok((aliases, _)) => aliases,
            Err(e) => exit_with_result(Err(e), color_choice),
        }
    };

    // By default clap renders subcommands as a single list which is hard to read given the number
    // of existing subcommands. We group the commands by their categories and create several
    // shorter lists which are easier to read.
    let command = {
        let command = get_full_command(&aliases, color_choice);
        let heading_style = command.get_styles().get_header().render();
        let heading_style_reset = command.get_styles().get_header().render_reset();
        let mut subcommands_by_category = String::new();

        use cmd::CommandCategory::*;
        const GROUPS: [(cmd::CommandCategory, &str); 7] = [
            (PatchInspection, "Patch inspection commands:"),
            (PatchManipulation, "Patch manipulation commands:"),
            (StackInspection, "Stack inspection commands:"),
            (StackManipulation, "Stack manipulation commands:"),
            (Administration, "Administration commands:"),
            (Alias, "Aliases:"),
            (Help, "Help:"),
        ];

        // Render each subcommand list individually with a custom template and by hiding other
        // subcommands.
        for (group_category, group_heading) in GROUPS {
            let mut command = command.clone().help_template(format!(
                "{heading_style}{group_heading}{heading_style_reset}\n{{subcommands}}"
            ));

            for stgit_command in cmd::STGIT_COMMANDS {
                command = command.mut_subcommand(stgit_command.name, |subcommand| {
                    subcommand.hide(stgit_command.category != group_category)
                });
            }

            for alias_name in aliases.keys() {
                command = command.mut_subcommand(alias_name, |subcommand| {
                    subcommand.hide(group_category != Alias)
                });
            }

            command = command.disable_help_subcommand(group_category != Help);

            write!(
                subcommands_by_category,
                "\n{}",
                command.render_help().ansi()
            )
            .expect("failed to render help");
        }

        // Render the full help by injecting the subcommand groups into the template.
        command.help_template(format!(
            "\
{{before-help}}{{about-with-newline}}
{{usage-heading}} {{usage}}
{subcommands_by_category}
{heading_style}Options:{heading_style_reset}
{{options}}{{after-help}}"
        ))
    };

    // full_app_help should only be called once it has been determined that the command
    // line does not have a viable subcommand or alias. Thus this get_matches_from()
    // call should print an appropriate help message and terminate the process.
    let err = command
        .try_get_matches_from(argv)
        .expect_err("command line should not have viable matches");
    exit_with_clap_error(&err)
}

/// Execute regular StGit subcommand.
///
/// The particular subcommand name must have previously been matched in `argv` such that
/// it is guaranteed to be matched again here.
///
/// N.B. a new top-level app instance is created to ensure that help messages are
/// formatted using the correct executable path (from `argv[0]`).
///
/// `infer_commands` determines whether nested subcommands may be abbreviated; the
/// subcommand name in `argv` must be exact. When `None`, the configuration is only
/// consulted if the subcommand has nested subcommands that may be abbreviated.
///
/// Nested subcommands spelled like long options, e.g. `stg branch --list`, are never
/// abbreviated.
fn execute_command(
    command: &cmd::StGitCommand,
    argv: Vec<OsString>,
    color_choice: Option<termcolor::ColorChoice>,
    infer_commands: Option<bool>,
) -> ! {
    let subcommand = (command.make)();
    let has_inferable_subcommands = subcommand.has_subcommands()
        && !subcommand
            .get_subcommands()
            .any(|nested| nested.get_name().starts_with('-'));
    let infer_commands = has_inferable_subcommands
        && match infer_commands {
            Some(infer_commands) => infer_commands,
            None => match get_dispatch_config() {
                Ok(config) => config.infer_commands,
                Err(e) => exit_with_result(Err(e), color_choice),
            },
        };

    match get_base_command(color_choice)
        .infer_subcommands(infer_commands)
        .subcommand(subcommand)
        .try_get_matches_from(argv)
    {
        Ok(top_matches) => {
            let (_sub_name, sub_matches) = top_matches
                .subcommand()
                .expect("this subcommand is already known to be in argv");
            exit_with_result((command.run)(sub_matches), color_choice)
        }

        Err(err) => exit_with_clap_error(&err),
    }
}

/// Execute shell alias subprocess.
///
/// If the child process fails, the parent process will be terminated, returning the
/// child's return code.
fn execute_shell_alias(
    alias: &alias::Alias,
    user_args: Vec<OsString>,
    color_choice: Option<termcolor::ColorChoice>,
    repo: Option<&gix::Repository>,
) -> ! {
    if let Some(first_arg) = user_args.first()
        && [OsString::from("-h"), OsString::from("--help")].contains(first_arg)
    {
        eprintln!("'{}' is aliased to '!{}'", alias.name, alias.command);
    }

    // TODO: Git chooses its shell path at compile time based on OS or user override.
    let shell_path = "sh";
    let shell_chars = b"|&;<>()$` *?[#~=%'\"\t\n\\";

    let mut command = if alias.command.as_bytes().find_byteset(shell_chars).is_some() {
        // Need to wrap in shell command
        let mut command = std::process::Command::new(shell_path);
        command.arg("-c");
        if user_args.is_empty() {
            command.arg(&alias.command);
        } else {
            command.arg(format!("{} \"$@\"", alias.command));
            command.arg(&alias.command);
        }
        command
    } else {
        std::process::Command::new(&alias.command)
    };
    command.args(user_args);

    if let Some(repo) = repo
        && let Some(work_dir) = repo.workdir()
    {
        command.current_dir(work_dir);
        if let Ok(Some(prefix)) = repo.prefix() {
            let mut prefix = prefix.as_os_str().to_owned();
            if !prefix.is_empty() {
                prefix.push("/");
            }
            command.env("GIT_PREFIX", prefix);
        }
    }

    match command.status().with_context(|| {
        format!(
            "while expanding shell alias `{}`: `{}`",
            alias.name, alias.command
        )
    }) {
        Ok(status) => {
            // Like git, report a child killed by a signal with 128 plus the signal number.
            #[cfg(unix)]
            let signal = std::os::unix::process::ExitStatusExt::signal(&status);
            #[cfg(not(unix))]
            let signal: Option<i32> = None;
            std::process::exit(
                status
                    .code()
                    .or_else(|| signal.map(|signal| 128 + signal))
                    .unwrap_or(-1),
            )
        }
        Err(e) => exit_with_result(Err(e), color_choice),
    }
}

/// Execute alias to StGit command.
///
/// Recursive aliases are detected.
///
/// The alias must name its StGit command exactly, regardless of `infer_commands`, so
/// that the meaning of a configured alias cannot change as commands or other aliases
/// are added. `infer_commands` still applies to any nested subcommand since it may come
/// from the user's arguments.
fn execute_stgit_alias(
    alias: &alias::Alias,
    exec_path: &OsString,
    user_args: Vec<OsString>,
    color_choice: Option<termcolor::ColorChoice>,
    aliases: &alias::Aliases,
    infer_commands: bool,
) -> ! {
    let result = match alias.split() {
        Ok(alias_args) => {
            if let Some(first_user_arg) = user_args.first()
                && [OsString::from("-h"), OsString::from("--help")].contains(first_user_arg)
            {
                eprintln!("'{}' is aliased to '{}'", alias.name, alias.command);
            }

            let mut user_args = user_args;
            let mut argv: Vec<OsString> =
                Vec::with_capacity(1 + alias_args.len() + user_args.len());
            argv.push(exec_path.clone());
            argv.extend(alias_args.iter().map(OsString::from));
            argv.append(&mut user_args);

            let resolved_cmd_name = alias_args
                .first()
                .expect("empty aliases are filtered in get_aliases()")
                .as_str();

            match find_subcommand(resolved_cmd_name, aliases, false) {
                Some(Subcommand::Command(command)) => {
                    execute_command(command, argv, color_choice, Some(infer_commands))
                }
                Some(Subcommand::Alias(_)) => Err(anyhow!("recursive alias `{}`", alias.name)),
                Some(Subcommand::Help) | None => Err(anyhow!(
                    "bad alias for `{}`: `{resolved_cmd_name}` is not a stg command",
                    alias.name,
                )),
            }
        }
        Err(reason) => Err(anyhow!("bad alias for `{}`: {reason}", alias.name)),
    };

    exit_with_result(result, color_choice)
}

/// Configuration affecting how subcommands and aliases are dispatched.
struct DispatchConfig {
    aliases: alias::Aliases,
    /// Whether unambiguous prefixes of subcommand and alias names are accepted
    /// (`stgit.infer-commands`).
    infer_commands: bool,
    repo: Option<gix::Repository>,
}

/// Get aliases mapping.
///
/// Since aliases are defined in git config files, an attempt is made to open a repo so
/// that its local config can be inspected along with the user global and system
/// configs.
///
/// N.B. the outcome of this alias search depends on the current directory and thus
/// depends on -C options having been previously processed.
pub(crate) fn get_aliases() -> Result<(alias::Aliases, Option<gix::Repository>)> {
    let DispatchConfig { aliases, repo, .. } = get_dispatch_config()?;
    Ok((aliases, repo))
}

/// Get aliases and other dispatch-related configuration.
///
/// See [`get_aliases()`] regarding how the configuration is located.
fn get_dispatch_config() -> Result<DispatchConfig> {
    let maybe_repo = gix::Repository::open().ok();
    let maybe_config = maybe_repo.as_ref().map(|repo| repo.config_snapshot());
    let config_file = maybe_config.as_ref().map(|snapshot| snapshot.plumbing());
    let global_config_file;
    let config_file = if let Some(config_file) = config_file {
        Some(config_file)
    } else {
        global_config_file = gix::config::File::from_globals().ok();
        global_config_file.as_ref()
    };
    let aliases = alias::get_aliases(config_file, |name| {
        STGIT_COMMANDS.iter().any(|command| command.name == name) || name == "help"
    })?;
    let infer_commands = config_file
        .map_or(Ok(None), |config_file| {
            config_file.boolean("stgit.infer-commands")
        })
        .map_err(|e| anyhow!("invalid config value `stgit.infer-commands`: {e}"))?
        .unwrap_or(false);
    Ok(DispatchConfig {
        aliases,
        infer_commands,
        repo: maybe_repo,
    })
}

/// Print user-facing message to stderr.
///
/// Any parts of `msg` enclosed in backticks (``) are highlighted in yellow.
///
/// Like git, failure to write to stderr, e.g. due to a broken pipe, is ignored.
fn print_message(
    label: &str,
    label_color: termcolor::Color,
    stderr: &mut termcolor::StandardStream,
    msg: &str,
) {
    let _ = write_message(label, label_color, stderr, msg);
}

fn write_message(
    label: &str,
    label_color: termcolor::Color,
    stderr: &mut termcolor::StandardStream,
    msg: &str,
) -> std::io::Result<()> {
    let mut color = termcolor::ColorSpec::new();
    stderr.set_color(color.set_fg(Some(label_color)).set_bold(true))?;
    write!(stderr, "{label}: ")?;
    stderr.set_color(color.set_fg(None).set_bold(false))?;
    let mut remainder: &str = msg;
    loop {
        let parts: Vec<&str> = remainder.splitn(3, '`').collect();
        match parts.len() {
            0 => {
                writeln!(stderr)?;
                break;
            }
            1 => {
                writeln!(stderr, "{}", parts[0])?;
                break;
            }
            2 => {
                writeln!(stderr, "{}`{}", parts[0], parts[1])?;
                break;
            }
            3 => {
                write!(stderr, "{}`", parts[0])?;
                stderr.set_color(color.set_fg(Some(termcolor::Color::Yellow)))?;
                write!(stderr, "{}", parts[1])?;
                stderr.set_color(color.set_fg(None))?;
                write!(stderr, "`")?;
                remainder = parts[2];
            }
            _ => panic!("unhandled split len"),
        }
    }
    Ok(())
}

/// Print user-facing informational message to stderr.
pub(crate) fn print_info_message(matches: &ArgMatches, msg: &str) {
    let mut stderr = color::get_color_stderr(matches);
    print_message("info", termcolor::Color::Blue, &mut stderr, msg);
}

/// Print user-facing warning message to stderr.
pub(crate) fn print_warning_message(matches: &ArgMatches, msg: &str) {
    let mut stderr = color::get_color_stderr(matches);
    print_message("warning", termcolor::Color::Yellow, &mut stderr, msg);
}

/// Print user-facing error message to stderr.
fn print_error_message(color_choice: Option<termcolor::ColorChoice>, err: &anyhow::Error) {
    use is_terminal::IsTerminal;
    let color_choice = color_choice.unwrap_or_else(|| {
        if std::io::stderr().is_terminal() {
            termcolor::ColorChoice::Auto
        } else {
            termcolor::ColorChoice::Never
        }
    });
    let mut stderr = termcolor::StandardStream::stderr(color_choice);
    let err_string = format!("{err:#}");
    print_message("error", termcolor::Color::Red, &mut stderr, &err_string);
}

/// Print file names with merge conflicts to stdout.
// TODO: this should print to stderr instead.
fn print_merge_conflicts() {
    let stupid = StupidContext::default();
    let cdup: OsString = stupid
        .rev_parse_cdup()
        .unwrap_or_else(|_| OsString::from(""));
    let conflicts: Vec<OsString> = stupid.diff_unmerged_names().unwrap_or_else(|_| Vec::new());
    let pathspecs = if cdup.is_empty() {
        conflicts
    } else {
        let mut pathspecs: Vec<OsString> = Vec::new();
        let cdup = std::path::Path::new(&cdup);
        for conflict in conflicts {
            let path: OsString = cdup.join(conflict).into();
            pathspecs.push(path);
        }
        pathspecs
    };
    stupid.status_short(Some(pathspecs)).unwrap_or_default();
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn subcommand_shorthand_resolution() {
        let mut aliases = alias::get_default_aliases();
        assert!(find_subcommand("del", &aliases, false).is_none());
        assert!(find_subcommand("st", &aliases, false).is_none());
        assert!(find_subcommand("he", &aliases, false).is_none());
        assert!(matches!(
            find_subcommand("delete", &aliases, false),
            Some(Subcommand::Command(cmd)) if cmd.name == "delete"
        ));
        assert!(matches!(
            find_subcommand("status", &aliases, false),
            Some(Subcommand::Alias(alias)) if alias.name == "status"
        ));
        assert!(matches!(
            find_subcommand("help", &aliases, false),
            Some(Subcommand::Help)
        ));

        assert!(matches!(
            find_subcommand("del", &aliases, true),
            Some(Subcommand::Command(cmd)) if cmd.name == "delete"
        ));
        assert!(matches!(
            find_subcommand("de", &aliases, true),
            Some(Subcommand::Command(cmd)) if cmd.name == "delete"
        ));
        assert!(matches!(
            find_subcommand("di", &aliases, true),
            Some(Subcommand::Command(cmd)) if cmd.name == "diff"
        ));
        assert!(find_subcommand("d", &aliases, true).is_none());
        assert!(find_subcommand("pu", &aliases, true).is_none());
        assert!(find_subcommand("res", &aliases, true).is_none());
        assert!(matches!(
            find_subcommand("rese", &aliases, true),
            Some(Subcommand::Command(cmd)) if cmd.name == "reset"
        ));
        assert!(matches!(
            find_subcommand("reso", &aliases, true),
            Some(Subcommand::Alias(alias)) if alias.name == "resolved"
        ));
        assert!(matches!(
            find_subcommand("st", &aliases, true),
            Some(Subcommand::Alias(alias)) if alias.name == "status"
        ));
        assert!(find_subcommand("h", &aliases, true).is_none());
        assert!(matches!(
            find_subcommand("he", &aliases, true),
            Some(Subcommand::Help)
        ));
        assert!(matches!(
            find_subcommand("hi", &aliases, true),
            Some(Subcommand::Command(cmd)) if cmd.name == "hide"
        ));

        aliases.insert(
            "show-stat".to_string(),
            alias::Alias::new("show-stat", "!git show --stat"),
        );
        assert!(find_subcommand("sho", &aliases, true).is_none());
        assert!(matches!(
            find_subcommand("show", &aliases, true),
            Some(Subcommand::Command(cmd)) if cmd.name == "show"
        ));
        assert!(matches!(
            find_subcommand("show-", &aliases, true),
            Some(Subcommand::Alias(alias)) if alias.name == "show-stat"
        ));
    }
}
