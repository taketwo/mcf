"""GitHub API integration for nvim-manager."""

import shutil
import subprocess
from dataclasses import dataclass
from datetime import UTC, datetime
from functools import cache
from http import HTTPStatus

import requests

from .logging import get_logger

logger = get_logger(__name__)


@dataclass(frozen=True)
class CommitInfo:
    """Commit information from GitHub API."""

    hash: str
    date: datetime


@cache
def make_auth_headers() -> dict[str, str]:
    """Make request headers that authenticate to GitHub with the ``gh`` token.

    Anonymous requests are throttled by GitHub (HTTP 429) regardless of the
    remaining rate limit, so a token is used whenever ``gh`` can provide one.
    The result is cached, so ``gh`` runs at most once per process. Callers must
    copy the returned dict before modifying it.

    Returns
    -------
    dict[str, str]
        ``Authorization`` header, or an empty dict if ``gh`` is not installed or
        not logged in.

    """
    gh = shutil.which("gh")
    if gh is None:
        logger.debug("gh not found, using anonymous GitHub API requests")
        return {}
    try:
        result = subprocess.run(
            [gh, "auth", "token"],
            capture_output=True,
            text=True,
            check=True,
        )
    except subprocess.CalledProcessError as e:
        logger.debug("gh auth token failed, using anonymous requests: %s", e)
        return {}
    return {"Authorization": f"Bearer {result.stdout.strip()}"}


def _raise_for_status(response: requests.Response) -> None:
    """Raise ``HTTPError`` that includes the message from GitHub's response body.

    Parameters
    ----------
    response : requests.Response
        Response to check.

    Raises
    ------
    requests.HTTPError
        If the response status is 4xx or 5xx.

    """
    if response.ok:
        return
    try:
        detail = response.json()["message"]
    except (ValueError, KeyError, TypeError):
        detail = response.text[:200]
    msg = f"{response.status_code} {response.reason} for {response.url}: {detail}"
    raise requests.HTTPError(msg, response=response)


def get_commit_info(repo: str, commit_hash: str | None = None) -> CommitInfo:
    """Get commit information from GitHub API.

    Fetches commit details and extracts hash and commit datetime. If no commit_hash
    is provided, fetches the latest commit from the default branch. Uses the direct
    commits API, falling back to the search API if the short hash is ambiguous with
    a non-commit git object (which causes a 422 from the direct endpoint).

    Parameters
    ----------
    repo : str
        Repository in format "owner/name".
    commit_hash : str | None
        Git commit hash to query (can be partial). If None, fetches latest commit.

    Returns
    -------
    CommitInfo
        Commit hash (full SHA) and date (datetime object in UTC).

    Raises
    ------
    requests.RequestException
        If GitHub API request fails.
    KeyError
        If response doesn't contain expected fields.
    RuntimeError
        If search API fallback returns no matches or multiple matches.

    """
    ref = commit_hash if commit_hash is not None else "HEAD"
    url = f"https://api.github.com/repos/{repo}/commits/{ref}"
    logger.debug("Fetching commit from GitHub API: %s", url)
    response = requests.get(url, timeout=30, headers=make_auth_headers())

    if (
        response.status_code == HTTPStatus.UNPROCESSABLE_ENTITY
        and commit_hash is not None
    ):
        # The short hash is ambiguous in the git object database — it matches
        # not just the target commit but also another object (blob or tree).
        # Fall back to the search API, which indexes commits only and can
        # resolve the prefix unambiguously.
        logger.debug(
            "Direct API returned 422 for %s, falling back to search API", commit_hash
        )
        search_url = (
            f"https://api.github.com/search/commits?q=repo:{repo}+hash:{commit_hash}"
        )
        response = requests.get(
            search_url,
            timeout=30,
            headers={
                **make_auth_headers(),
                "Accept": "application/vnd.github.cloak-preview",
            },
        )
        _raise_for_status(response)
        search_data = response.json()
        total_count = search_data.get("total_count", 0)
        if total_count == 0:
            msg = f"No commit found for hash: {commit_hash}"
            raise RuntimeError(msg)
        if total_count > 1:
            msg = f"Ambiguous hash: {commit_hash} matches {total_count} commits"
            raise RuntimeError(msg)
        data = search_data["items"][0]
    else:
        _raise_for_status(response)
        data = response.json()

    full_hash = str(data["sha"])
    commit_date_iso = str(data["commit"]["committer"]["date"])

    # Parse ISO date to datetime object, assuming UTC if no timezone info included
    commit_date = datetime.fromisoformat(commit_date_iso)
    if commit_date.tzinfo is None:
        commit_date = commit_date.replace(tzinfo=UTC)
    else:
        commit_date = commit_date.astimezone(UTC)

    logger.debug("Commit info fetched, hash: %s, date: %s", full_hash, commit_date)
    return CommitInfo(hash=full_hash, date=commit_date)


def get_file_diff(
    repo: str,
    base_commit: str,
    head_commit: str,
    file_path: str,
) -> str | None:
    """Get diff for a specific file between two commits.

    Uses GitHub compare API to fetch diff content for a specific file between two
    commits. Returns None if no changes found or API call fails.

    Parameters
    ----------
    repo : str
        Repository in format "owner/name".
    base_commit : str
        Base commit hash (older version).
    head_commit : str
        Head commit hash (newer version).
    file_path : str
        Path to file within repository (e.g., "runtime/doc/news.txt").

    Returns
    -------
    str | None
        Diff content for the specific file, or None if no changes or error.

    """
    if base_commit == head_commit:
        logger.debug("Base and head commits are identical, no diff needed")
        return None

    compare_url = (
        f"https://api.github.com/repos/{repo}/compare/{base_commit}...{head_commit}"
    )
    logger.debug("Fetching file diff from GitHub API: %s", compare_url)

    try:
        response = requests.get(
            compare_url,
            timeout=30,
            headers={
                **make_auth_headers(),
                "Accept": "application/vnd.github.v3.diff",
            },
        )
        _raise_for_status(response)
        full_diff = response.text

        # Extract diff for specific file
        diff_lines = full_diff.split("\n")
        file_diff_lines = []
        in_target_file = False

        for line in diff_lines:
            # Check for file header
            if line.startswith("diff --git") and file_path in line:
                in_target_file = True
                file_diff_lines.append(line)
            elif line.startswith("diff --git") and in_target_file:
                # Started a new file, stop collecting
                break
            elif in_target_file:
                file_diff_lines.append(line)

        if not file_diff_lines:
            logger.debug("No changes found for file %s", file_path)
        else:
            file_diff = "\n".join(file_diff_lines)
            logger.debug(
                "Found diff for file %s (%d lines)",
                file_path,
                len(file_diff_lines),
            )
            return file_diff

    except requests.RequestException as e:
        logger.debug("Failed to fetch diff from GitHub API: %s", e)

    return None
