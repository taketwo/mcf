import io
import logging
import re
from contextlib import contextmanager, redirect_stderr

import pytest
from rich.color import Color
from rich.text import Text

from {{ cookiecutter.package_name }}.logging import configure_logging, get_logger

logger = get_logger("mymodule")


class Terminal(io.StringIO):
    """A stream that is attached to an interactive terminal."""

    def isatty(self):
        return True


@pytest.fixture(autouse=True)
def terminal_settings(monkeypatch):
    """Give the terminal colors and wide lines, whatever runs the tests."""
    monkeypatch.setenv("TERM", "xterm-256color")
    monkeypatch.setenv("COLUMNS", "200")
    monkeypatch.delenv("NO_COLOR", raising=False)


@contextmanager
def configured_logging(*, terminal=False, **options):
    """Configure logging, and yield the stream that stands in for stderr.

    The options are those of `configure_logging`.
    """
    stderr = Terminal() if terminal else io.StringIO()
    with redirect_stderr(stderr):
        configure_logging(**options)
        yield stderr


def test_debug_message_is_left_out_by_default():
    with configured_logging() as stderr:
        logger.debug("some detail")
        logger.info("all good")
    assert "some detail" not in stderr.getvalue()
    assert "all good" in stderr.getvalue()


def test_debug_message_is_shown_in_debug_mode():
    with configured_logging(debug=True) as stderr:
        logger.debug("some detail")
    assert "some detail" in stderr.getvalue()


@pytest.mark.parametrize("debug", [False, True])
def test_other_libraries_log_only_warnings(debug):
    logging.getLogger().setLevel(logging.DEBUG)
    with configured_logging(debug=debug) as stderr:
        logging.getLogger("thirdparty").info("all good")
        logging.getLogger("thirdparty").warning("heads up")
    assert "all good" not in stderr.getvalue()
    assert "heads up" in stderr.getvalue()


def test_configuring_again_does_not_repeat_messages():
    with configured_logging() as stderr:
        configure_logging()
        logger.info("all good")
    assert stderr.getvalue().count("all good") == 1


def test_line_has_the_time_level_and_logger():
    with configured_logging() as stderr:
        logger.warning("heads up")
    time = r"\d{4}-\d{2}-\d{2} \d{2}:\d{2}:\d{2}"
    line = rf"{time} \[WARNING\] {re.escape(logger.name)}: heads up\n"
    assert re.fullmatch(line, stderr.getvalue())


@pytest.mark.parametrize(
    ("level", "colors"),
    [
        pytest.param(logging.INFO, [], id="info"),
        pytest.param(logging.WARNING, ["yellow"], id="warning"),
        pytest.param(logging.ERROR, ["red"], id="error"),
        pytest.param(logging.CRITICAL, ["red"], id="critical"),
    ],
)
def test_terminal_shows_only_the_message_in_the_color_of_its_level(level, colors):
    with configured_logging(terminal=True) as stderr:
        logger.log(level, "a message")
    line = Text.from_ansi(stderr.getvalue())
    assert line.plain.rstrip() == "a message"
    assert [span.style.color.number for span in line.spans] == [
        Color.parse(color).number for color in colors
    ]


def test_terminal_shows_the_time_level_and_file_in_debug_mode():
    with configured_logging(debug=True, terminal=True) as stderr:
        logger.warning("heads up")
    line = Text.from_ansi(stderr.getvalue()).plain
    assert re.search(r"\d{2}:\d{2}:\d{2}", line)
    assert "WARNING" in line
    assert "test_logging.py" in line


def test_terminal_shows_the_variables_of_a_traceback_in_debug_mode():
    temperature = "hot"
    with pytest.raises(ValueError, match="invalid literal") as caught:
        int(temperature)
    with configured_logging(debug=True, terminal=True) as stderr:
        logger.error("no number", exc_info=caught.value)
    # The repr differs from the source, which the traceback shows as well.
    assert f"temperature = {temperature!r}" in Text.from_ansi(stderr.getvalue()).plain


@pytest.mark.parametrize("debug", [False, True])
@pytest.mark.parametrize("message", ["got list[int]", "no [/b] tag to close"])
def test_terminal_shows_brackets_as_they_are(debug, message):
    with configured_logging(debug=debug, terminal=True) as stderr:
        logger.warning(message)
    assert message in Text.from_ansi(stderr.getvalue()).plain


@pytest.mark.parametrize("name", ["mymodule", "{{ cookiecutter.package_name }}.mymodule"])
def test_logger_belongs_to_the_package(name):
    assert get_logger(name).name == "{{ cookiecutter.package_name }}.mymodule"
