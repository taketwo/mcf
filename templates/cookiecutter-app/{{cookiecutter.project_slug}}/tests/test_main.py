lazy from collections.abc import Iterator

import click
import pytest
from click.testing import CliRunner

from {{ cookiecutter.package_name }}.main import cli


def test_hello(runner: CliRunner) -> None:
    result = runner.invoke(cli, ["hello"])
    assert result.exit_code == 0
    assert result.stdout == "Hello, World!\n"


def test_hello_with_name(runner: CliRunner) -> None:
    result = runner.invoke(cli, ["hello", "--name", "TestUser"])
    assert result.exit_code == 0
    assert result.stdout == "Hello, TestUser!\n"


def test_hello_with_greeting(runner: CliRunner) -> None:
    result = runner.invoke(cli, ["--greeting", "Hi", "hello"])
    assert result.exit_code == 0
    assert result.stdout == "Hi, World!\n"


def test_debug_flag(runner: CliRunner) -> None:
    result = runner.invoke(cli, ["--debug", "hello"])
    assert result.exit_code == 0
    assert result.stdout == "Hello, World!\n"


SUMMARY_LIMIT = 50


def _walk(
    command: click.Command,
    path: tuple[str, ...],
) -> Iterator[tuple[tuple[str, ...], click.Command]]:
    yield path, command
    if isinstance(command, click.Group):
        ctx = click.Context(command)
        for name in command.list_commands(ctx):
            subcommand = command.get_command(ctx, name)
            assert subcommand is not None
            yield from _walk(subcommand, (*path, name))


@pytest.fixture(scope="module")
def commands() -> dict[tuple[str, ...], click.Command]:
    """Every command in the tree by its path under the root, which is ``()``."""
    return dict(_walk(cli, ()))


@pytest.fixture(scope="module")
def parameters(commands) -> dict[str, click.Option | click.Argument]:
    """Every visible argument and option, by its command's path and its name."""
    return {
        " ".join(["{{ cookiecutter.package_name }}", *path, param.name or ""]): param
        for path, command in commands.items()
        for param in command.params
        if isinstance(param, click.Argument)
        or (isinstance(param, click.Option) and not param.hidden)
    }


def test_every_command_has_help(runner, commands) -> None:
    for path in commands:
        assert runner.invoke(cli, [*path, "--help"]).exit_code == 0, path


def test_summaries_fit_group_listings(commands) -> None:
    truncated = [
        " ".join(["{{ cookiecutter.package_name }}", *path])
        for path, command in commands.items()
        if path and command.get_short_help_str(SUMMARY_LIMIT).endswith("...")
    ]
    assert truncated == []


def test_every_parameter_has_help(parameters) -> None:
    assert [name for name, param in parameters.items() if not param.help] == []


def test_parameter_help_ends_with_period(parameters) -> None:
    unfinished = [
        name
        for name, param in parameters.items()
        if param.help and not param.help.endswith(".")
    ]
    assert unfinished == []


def test_valued_options_name_their_values(parameters) -> None:
    unnamed = [
        name
        for name, param in parameters.items()
        if isinstance(param, click.Option)
        and not param.is_flag
        and not param.count
        and not isinstance(param.type, click.Choice)
        and param.metavar is None
    ]
    assert unnamed == []
