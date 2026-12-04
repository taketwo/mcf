"""Tests for GitHub API authentication and error reporting."""

import re
import secrets
from datetime import UTC, datetime
from http import HTTPStatus

import pytest
import requests

from nvim_manager import github
from nvim_manager.github import (
    CommitInfo,
    get_commit_info,
    get_file_diff,
    make_auth_headers,
)

REPO = "neovim/neovim"
API = "https://api.github.com/"
THROTTLED = "This endpoint is temporarily being throttled. Please try again later."

LATEST = CommitInfo(
    "9ac77ca7017c81c54ef9107e55445da912d210ff",
    datetime(2026, 12, 4, 13, 20, 50, tzinfo=UTC),
)
EARLIER = CommitInfo(
    "1f0e5d3c8b7a6f5e4d3c2b1a0f9e8d7c6b5a4f3e",
    datetime(2026, 12, 3, 9, 5, 0, tzinfo=UTC),
)

NEWS_DIFF = "diff --git a/runtime/doc/news.txt b/runtime/doc/news.txt\n+new feature"
OTHER_DIFF = "diff --git a/src/nvim/main.c b/src/nvim/main.c\n+unrelated"


class FakeGitHub:
    """GitHub REST API that throttles anonymous requests like the real one."""

    def __init__(self, token):
        self.token = token
        self._commits = []
        self._ambiguous_prefix = None
        self._diff = ""
        self._failure = None
        self._failing_path = ""

    def publish(self, *commits, ambiguous_prefix=None, diff=""):
        """Serve ``commits`` newest first; a ``diff`` is the compare of any two."""
        self._commits = list(commits)
        self._ambiguous_prefix = ambiguous_prefix
        self._diff = diff

    def fail(self, status, body, *, path=""):
        """Answer requests whose URL contains ``path`` with ``status`` and ``body``."""
        self._failure = (status, body)
        self._failing_path = path

    def get(self, url, *, headers=None, timeout=None):
        if timeout is None:
            msg = f"request without a timeout: {url}"
            raise AssertionError(msg)
        headers = headers or {}
        if self._failure is not None and self._failing_path in url:
            return self._respond(url, *self._failure)
        if headers.get("Authorization") != f"Bearer {self.token}":
            return self._respond(
                url, HTTPStatus.TOO_MANY_REQUESTS, f'{{"message": "{THROTTLED}"}}'
            )

        path = url.removeprefix(API)
        if path.startswith(f"repos/{REPO}/commits/"):
            return self._get_commit(url, path.rsplit("/", 1)[1])
        if path.startswith(f"search/commits?q=repo:{REPO}+hash:"):
            return self._search_commits(url, headers, path.rsplit(":", 1)[1])
        if path.startswith(f"repos/{REPO}/compare/"):
            return self._compare(url, headers)
        msg = f"unexpected request: {url}"
        raise AssertionError(msg)

    def _get_commit(self, url, ref):
        if self._ambiguous_prefix and ref.startswith(self._ambiguous_prefix):
            return self._respond(
                url, HTTPStatus.UNPROCESSABLE_ENTITY, '{"message": "ambiguous"}'
            )
        matches = [c for c in self._commits if ref == "HEAD" or c.hash.startswith(ref)]
        if not matches:
            return self._respond(url, HTTPStatus.NOT_FOUND, '{"message": "Not Found"}')
        return self._respond(url, HTTPStatus.OK, _commit_json(matches[0]))

    def _search_commits(self, url, headers, prefix):
        if headers.get("Accept") != "application/vnd.github.cloak-preview":
            return self._respond(
                url, HTTPStatus.UNSUPPORTED_MEDIA_TYPE, '{"message": "Unsupported"}'
            )
        matches = [c for c in self._commits if c.hash.startswith(prefix)]
        items = ", ".join(_commit_json(c) for c in matches)
        body = f'{{"total_count": {len(matches)}, "items": [{items}]}}'
        return self._respond(url, HTTPStatus.OK, body)

    def _compare(self, url, headers):
        if headers.get("Accept") != "application/vnd.github.v3.diff":
            return self._respond(
                url, HTTPStatus.UNSUPPORTED_MEDIA_TYPE, '{"message": "Unsupported"}'
            )
        return self._respond(url, HTTPStatus.OK, self._diff)

    @staticmethod
    def _respond(url, status, body):
        response = requests.Response()
        response.status_code = status
        response.reason = HTTPStatus(status).phrase
        response.url = url
        response._content = body.encode()
        return response


def _commit_json(commit):
    date = commit.date.strftime("%Y-%m-%dT%H:%M:%SZ")
    return (
        f'{{"sha": "{commit.hash}", "commit": {{"committer": {{"date": "{date}"}}}}}}'
    )


@pytest.fixture(autouse=True)
def gh_bin(tmp_path, monkeypatch):
    """Empty directory that is all of PATH, so the machine's ``gh`` never runs."""
    directory = tmp_path / "bin"
    directory.mkdir()
    monkeypatch.setenv("PATH", str(directory))
    make_auth_headers.cache_clear()
    yield directory
    make_auth_headers.cache_clear()


@pytest.fixture
def install_gh(gh_bin):
    """Install a fake ``gh`` that prints ``token``, or fails when logged out."""

    def install(token):
        script = gh_bin / "gh"
        script.write_text(
            f"#!/bin/sh\necho {token}\n" if token else "#!/bin/sh\nexit 1\n"
        )
        script.chmod(0o755)

    return install


@pytest.fixture
def fake_github(monkeypatch):
    api = FakeGitHub(token=f"ghp_{secrets.token_hex(8)}")
    monkeypatch.setattr(github.requests, "get", api.get)
    return api


@pytest.fixture
def authenticated(fake_github, install_gh):
    install_gh(fake_github.token)
    return fake_github


def test_latest_commit_is_read_with_the_gh_token(authenticated):
    authenticated.publish(LATEST, EARLIER)

    assert get_commit_info(REPO) == LATEST


def test_commit_is_found_by_hash_prefix(authenticated):
    authenticated.publish(LATEST, EARLIER)

    assert get_commit_info(REPO, EARLIER.hash[:7]) == EARLIER


def test_ambiguous_hash_prefix_is_resolved_with_the_gh_token(authenticated):
    prefix = EARLIER.hash[:7]
    authenticated.publish(LATEST, EARLIER, ambiguous_prefix=prefix)

    assert get_commit_info(REPO, prefix) == EARLIER


def test_news_diff_is_read_with_the_gh_token(authenticated):
    authenticated.publish(LATEST, EARLIER, diff=f"{OTHER_DIFF}\n{NEWS_DIFF}")

    diff = get_file_diff(REPO, EARLIER.hash, LATEST.hash, "runtime/doc/news.txt")

    assert diff == NEWS_DIFF


def test_gh_token_is_read_once(install_gh):
    install_gh("first")
    headers = make_auth_headers()
    install_gh("second")

    assert make_auth_headers() == headers


def test_commit_is_throttled_without_gh(fake_github):
    fake_github.publish(LATEST)

    with pytest.raises(requests.HTTPError, match=r"429 Too Many Requests.*throttled"):
        get_commit_info(REPO)


def test_commit_is_throttled_when_gh_is_logged_out(fake_github, install_gh):
    install_gh(None)
    fake_github.publish(LATEST)

    with pytest.raises(requests.HTTPError, match=r"429 Too Many Requests.*throttled"):
        get_commit_info(REPO)


@pytest.mark.parametrize(
    ("status", "body"),
    [
        pytest.param(502, "bad gateway", id="not-json"),
        pytest.param(500, '{"error": "boom"}', id="json-without-message"),
        pytest.param(500, "[1, 2]", id="json-list"),
    ],
)
def test_error_shows_the_response_body_when_it_has_no_message(
    fake_github, status, body
):
    fake_github.fail(status, body)

    with pytest.raises(requests.HTTPError, match=f"{status} .*{re.escape(body)}"):
        get_commit_info(REPO)


def test_error_shows_only_the_start_of_a_long_body(fake_github):
    fake_github.fail(502, "x" * 500)

    with pytest.raises(requests.HTTPError) as error:
        get_commit_info(REPO)

    assert "x" * 200 in str(error.value)
    assert "x" * 201 not in str(error.value)


def test_error_carries_the_response(fake_github):
    fake_github.fail(502, "bad gateway")

    with pytest.raises(requests.HTTPError) as error:
        get_commit_info(REPO)

    assert error.value.response.status_code == HTTPStatus.BAD_GATEWAY


def test_search_error_shows_the_response_message(authenticated):
    prefix = EARLIER.hash[:7]
    authenticated.publish(LATEST, EARLIER, ambiguous_prefix=prefix)
    authenticated.fail(502, '{"message": "search is down"}', path="/search/")

    with pytest.raises(requests.HTTPError, match=r"502 .*search is down"):
        get_commit_info(REPO, prefix)
