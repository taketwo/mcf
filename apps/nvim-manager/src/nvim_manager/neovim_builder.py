"""Neovim build system."""

import hashlib
import re
import shutil
import subprocess
import tempfile
from pathlib import Path
from typing import TextIO

from git import Repo

from .logging import get_logger
from .utils import run_command

logger = get_logger(__name__)

# Substrings that show up in CMake/curl output when a dependency download
# fails due to a transient network issue rather than a real build problem.
_NETWORK_FAILURE_MARKERS = (
    "Each download failed!",
    "Failure when receiving data from the peer",
    "Could not resolve host",
    "Connection died",
    "Operation timed out",
    "SSL connect error",
    "Empty reply from server",
)


# Hex digits of the cache key digest used in a ghostty cache entry name.
_GHOSTTY_KEY_LENGTH = 12
# Name of a complete ghostty cache entry; one still being assembled has a suffix.
_GHOSTTY_ENTRY_NAME = re.compile(rf"ghostty-[0-9a-f]{{{_GHOSTTY_KEY_LENGTH}}}")


def _is_network_failure(output: str) -> bool:
    """Check whether build output indicates a transient network failure.

    Parameters
    ----------
    output : str
        Captured stdout and stderr from a failed build step.

    Returns
    -------
    bool
        True if the failure looks like a transient network or download error
        rather than a genuine compilation problem.

    """
    return any(marker in output for marker in _NETWORK_FAILURE_MARKERS)


def _zig_version() -> str:
    """Return the version of the zig compiler on PATH."""
    return run_command(["zig", "version"], capture_output=True).stdout.strip()


def _copy_ghostty(source_prefix: Path, target_prefix: Path) -> None:
    """Copy libghostty-vt headers and static library between install prefixes.

    Parameters
    ----------
    source_prefix : Path
        Prefix holding ``include/ghostty/`` and ``lib/libghostty-vt.a``.
    target_prefix : Path
        Prefix to copy them into; created if missing.

    """
    shutil.copytree(
        source_prefix / "include" / "ghostty", target_prefix / "include" / "ghostty"
    )
    (target_prefix / "lib").mkdir(parents=True, exist_ok=True)
    shutil.copy2(source_prefix / "lib" / "libghostty-vt.a", target_prefix / "lib")


def _store_ghostty(deps_prefix: Path, cache_dir: Path) -> None:
    """Store libghostty-vt from a deps prefix as a ghostty cache entry.

    An existing entry is always complete. If another build stored the same entry
    first, its copy is kept.

    Parameters
    ----------
    deps_prefix : Path
        Install prefix of the dependencies build (``build/deps/usr``).
    cache_dir : Path
        Ghostty cache entry to create.

    """
    cache_dir.parent.mkdir(parents=True, exist_ok=True)
    # Assemble next to the entry and rename into place, which is atomic on one filesystem
    with tempfile.TemporaryDirectory(
        prefix=f"{cache_dir.name}-", dir=cache_dir.parent
    ) as temp_dir:
        entry = Path(temp_dir) / "entry"
        _copy_ghostty(deps_prefix, entry)
        try:
            entry.rename(cache_dir)
        except OSError:
            if not cache_dir.is_dir():
                raise
            logger.debug(
                "Another build stored libghostty-vt in cache %s first, keeping its copy",
                cache_dir,
            )


class NeovimBuildError(Exception):
    """Base exception for Neovim build failures."""


class NeovimCloneError(NeovimBuildError):
    """Exception raised when git clone operations fail."""


class NeovimCompileError(NeovimBuildError):
    """Exception raised when compilation fails."""


class NeovimBuilder:
    """Builds Neovim from source code at specified Git commit.

    This class manages the complete build process for Neovim using optimized shallow
    clones and caching. Build artifacts and logs are preserved for debugging.

    Attributes
    ----------
    build_cache : Path
        Root directory for caching built installations.
    deps_cache : Path
        Root directory for caching build dependencies across builds.
    repository : str
        GitHub repository in format 'owner/repo' (e.g., 'neovim/neovim').

    """

    def __init__(
        self,
        build_cache: Path,
        deps_cache: Path,
        repository: str,
        build_cache_size_limit: int,
    ) -> None:
        """Initialize Neovim builder with cache directory and repository.

        Parameters
        ----------
        build_cache : Path
            Root directory for caching built Neovim installations.
        deps_cache : Path
            Root directory for caching build dependencies across builds.
        repository : str
            GitHub repository in format 'owner/repo' (e.g., 'neovim/neovim').
        build_cache_size_limit : int
            Maximum number of cached editor and deps builds to retain. When
            exceeded, the oldest are automatically pruned.

        """
        self.build_cache = build_cache
        self.build_cache.mkdir(parents=True, exist_ok=True)
        self.deps_cache = deps_cache
        self.repository = repository
        self.build_cache_size_limit = build_cache_size_limit

    def build_commit(self, commit_hash: str) -> Path:
        """Build Neovim from a specific commit hash.

        Creates an optimized shallow clone of the specific commit, builds Neovim using
        the standard two-stage CMake process, and installs to the build cache.

        Parameters
        ----------
        commit_hash : str
            Git commit hash to build.

        Returns
        -------
        Path
            Path to the built nvim executable in build cache.

        Raises
        ------
        NeovimCloneError
            If git operations fail.
        NeovimCompileError
            If build process fails or executable not found.

        """
        short_hash = commit_hash[:8]
        logger.debug("Building Neovim from commit %s", short_hash)

        # Check cache first
        install_cache_dir = self.build_cache / short_hash
        nvim_executable = install_cache_dir / "bin" / "nvim"
        if nvim_executable.exists():
            logger.debug(
                "Found cached Neovim binary for commit %s at %s",
                short_hash,
                nvim_executable,
            )
            return nvim_executable

        # Perform fresh build
        install_cache_dir = self.build_cache / short_hash
        nvim_executable = install_cache_dir / "bin" / "nvim"

        # Create temporary directory for this build (preserved for debugging)
        with tempfile.TemporaryDirectory(
            prefix=f"nvim-manager-{short_hash}-",
            delete=False,
        ) as temp_dir_str:
            temp_dir = Path(temp_dir_str)
            logger.debug(
                "Using temporary directory: %s (preserved for debugging)",
                temp_dir,
            )

            # Setup build directories
            source_dir = temp_dir / "source"
            build_dir = temp_dir / "build"

            # Clone and build
            self._shallow_clone_commit(commit_hash, source_dir)
            self._compile_and_install(source_dir, build_dir, install_cache_dir)

        # Verify executable was created
        if not nvim_executable.exists():
            msg = f"Build completed but executable not found at {nvim_executable}"
            logger.error(msg)
            raise NeovimCompileError(msg)

        logger.debug(
            "Successfully built Neovim for commit %s: %s",
            short_hash,
            nvim_executable,
        )

        self._prune_build_cache()

        return nvim_executable

    def _shallow_clone_commit(self, commit_hash: str, target_dir: Path) -> None:
        """Create a minimal clone for the specific commit.

        Uses shallow clone approach to minimize download:
        1. Shallow clone with depth=1 to get repo structure
        2. Fetch only the specific commit
        3. Checkout the commit

        This preserves git information for version generation while minimizing
        data transfer.

        Parameters
        ----------
        commit_hash : str
            Git commit hash to clone.
        target_dir : Path
            Directory to clone into.

        Raises
        ------
        NeovimCloneError
            If git operations fail.

        """
        short_hash = commit_hash[:8]
        logger.debug("Creating minimal clone for commit %s", short_hash)

        try:
            repo_url = f"https://github.com/{self.repository}.git"

            # Shallow clone to get repo structure
            repo = Repo.clone_from(repo_url, target_dir, depth=1)

            # Fetch the specific commit
            logger.debug("Fetching specific commit %s", short_hash)
            repo.git.fetch("--depth=1", "origin", commit_hash)

            # Checkout the commit
            logger.debug("Checking out commit %s", short_hash)
            repo.git.checkout(commit_hash)

            logger.debug("Shallow clone completed for commit %s", short_hash)

        except Exception as e:
            msg = f"Failed to clone commit {short_hash}: {e}"
            logger.exception(msg)
            raise NeovimCloneError(msg) from e

    def _ghostty_cache_dir(self, source_dir: Path) -> Path | None:
        """Return the cache entry for the libghostty-vt a source tree would build.

        The key covers everything that determines the built library: the pinned
        tarball hash, the zig version, and ``BuildGhostty.cmake`` (zig build flags).

        Parameters
        ----------
        source_dir : Path
            Neovim source directory.

        Returns
        -------
        Path | None
            Cache entry path (it may not exist yet), or None if the commit predates
            libghostty-vt.

        """
        deps_lines = (source_dir / "cmake.deps" / "deps.txt").read_text().splitlines()
        source_sha256 = next(
            (
                line.removeprefix("GHOSTTY_SHA256 ").strip()
                for line in deps_lines
                if line.startswith("GHOSTTY_SHA256 ")
            ),
            None,
        )
        if source_sha256 is None:
            return None
        key = hashlib.sha256()
        key.update(source_sha256.encode())
        key.update(b"\0")
        key.update(_zig_version().encode())
        key.update(b"\0")
        key.update(
            (source_dir / "cmake.deps" / "cmake" / "BuildGhostty.cmake").read_bytes()
        )
        return self.deps_cache / f"ghostty-{key.hexdigest()[:_GHOSTTY_KEY_LENGTH]}"

    def _compile_and_install(
        self,
        source_dir: Path,
        build_dir: Path,
        install_dir: Path,
    ) -> None:
        """Compile and install Neovim using the two-stage CMake process.

        libghostty-vt comes from the ghostty cache when it holds a matching entry;
        otherwise it is built and, once the whole build succeeds, stored there.

        Parameters
        ----------
        source_dir : Path
            Directory containing Neovim source code.
        build_dir : Path
            Directory for building.
        install_dir : Path
            Directory to install the built executable.

        Raises
        ------
        NeovimCompileError
            If any build step fails.

        """
        logger.debug("Starting compilation and install process")
        logger.debug("Source directory: %s", source_dir)
        logger.debug("Build directory: %s", build_dir)
        logger.debug("Install directory: %s", install_dir)

        build_dir.mkdir(parents=True, exist_ok=True)
        deps_build_dir = build_dir / "deps"
        deps_prefix = deps_build_dir / "usr"

        ghostty_cache_dir = self._ghostty_cache_dir(source_dir)
        ghostty_cached = ghostty_cache_dir is not None and ghostty_cache_dir.is_dir()
        if ghostty_cache_dir is None:
            logger.debug("Commit predates libghostty-vt, skipping the ghostty cache")
        elif ghostty_cached:
            logger.debug(
                "Restoring libghostty-vt from cache %s instead of building it",
                ghostty_cache_dir,
            )
            # Mark the entry as recently used, so pruning keeps it
            ghostty_cache_dir.touch()
            # Stage 1 then skips ghostty and only adds the other deps to the prefix
            _copy_ghostty(ghostty_cache_dir, deps_prefix)
        else:
            logger.debug(
                "No libghostty-vt in cache %s yet, building it from source",
                ghostty_cache_dir,
            )

        # Build command sequence for Neovim two-stage process
        commands = [
            # Stage 1: Build dependencies
            [
                "cmake",
                "-S",
                str(source_dir / "cmake.deps"),
                "-B",
                str(deps_build_dir),
                "-G",
                "Ninja",
                "-D",
                "CMAKE_BUILD_TYPE=Release",
                *(["-DUSE_BUNDLED_GHOSTTY=OFF"] if ghostty_cached else []),
            ],
            ["cmake", "--build", str(deps_build_dir)],
            # Stage 2: Build Neovim
            [
                "cmake",
                "-S",
                str(source_dir),
                "-B",
                str(build_dir),
                "-G",
                "Ninja",
                "-D",
                "CMAKE_BUILD_TYPE=Release",
                f"-DDEPS_PREFIX={deps_prefix}",
                f"-DCMAKE_INSTALL_PREFIX={install_dir}",
            ],
            ["cmake", "--build", str(build_dir)],
            # Install Neovim
            ["cmake", "--install", str(build_dir)],
        ]

        logger.debug("Executing %d build commands", len(commands))
        logger.debug("Build logs will be preserved in %s for debugging", build_dir)

        # Execute commands with logging
        stdout_log = build_dir / "build_stdout.log"
        stderr_log = build_dir / "build_stderr.log"

        with stdout_log.open("w") as stdout_f, stderr_log.open("w") as stderr_f:
            for i, command in enumerate(commands, 1):
                logger.debug(
                    "Executing command %d/%d: %s",
                    i,
                    len(commands),
                    " ".join(command),
                )
                failure_output = self._execute_build_command(
                    command,
                    source_dir,
                    stdout_f,
                    stderr_f,
                )
                if failure_output is not None:
                    if _is_network_failure(failure_output):
                        msg = (
                            f"Build failed at step {i}/{len(commands)} due to a transient "
                            f"network error while downloading dependencies; retry the sync. "
                            f"Logs preserved in {build_dir}"
                        )
                    else:
                        msg = f"Build failed at step {i}/{len(commands)}; logs preserved in {build_dir}"
                    logger.error(msg)
                    raise NeovimCompileError(msg)

        if ghostty_cache_dir is not None and not ghostty_cached:
            # Only after a successful build, so a library that fails to link is not kept
            logger.debug("Storing built libghostty-vt in cache %s", ghostty_cache_dir)
            _store_ghostty(deps_prefix, ghostty_cache_dir)
            self._prune_ghostty_cache()

    def _execute_build_command(
        self,
        args: list[str],
        cwd: Path,
        stdout_file: TextIO,
        stderr_file: TextIO,
    ) -> str | None:
        """Execute build command and preserve output for debugging.

        Parameters
        ----------
        args : list[str]
            Command and arguments to execute.
        cwd : Path
            Working directory for command execution.
        stdout_file : TextIO
            File handle to write stdout output to.
        stderr_file : TextIO
            File handle to write stderr output to.

        Returns
        -------
        str | None
            None if the command succeeded, otherwise its combined stdout and
            stderr for diagnosing the failure.

        """
        command_str = " ".join(args)

        # Log command execution to both files
        header = f"\n=== Executing: {command_str} ===\n"
        stdout_file.write(header)
        stderr_file.write(header)
        stdout_file.flush()
        stderr_file.flush()

        try:
            result = run_command(args, cwd=cwd, capture_output=True)
        except subprocess.CalledProcessError as e:
            # Preserve error details for debugging
            error_msg = f"Command failed with exit code {e.returncode}: {e}\n"
            stderr_file.write(error_msg)

            # Extract output from CalledProcessError
            if e.stdout:
                stdout_file.write(e.stdout)
            if e.stderr:
                stderr_file.write(e.stderr)

            stdout_file.flush()
            stderr_file.flush()
            return (e.stdout or "") + (e.stderr or "")
        else:
            # Write successful output
            if result.stdout:
                stdout_file.write(result.stdout)
                stdout_file.write("\n")
            if result.stderr:
                stderr_file.write(result.stderr)
                stderr_file.write("\n")
            stdout_file.flush()
            stderr_file.flush()
            return None

    def _prune_ghostty_cache(self) -> None:
        """Remove the least recently used ghostty cache entries beyond the size limit.

        Entries that other builds are still assembling are left alone.

        """
        entries = [
            entry
            for entry in self.deps_cache.iterdir()
            if entry.is_dir() and _GHOSTTY_ENTRY_NAME.fullmatch(entry.name)
        ]
        entries_to_remove = len(entries) - self.build_cache_size_limit
        if entries_to_remove <= 0:
            return

        # A cache hit refreshes the modification time, so this orders by last use
        entries.sort(key=lambda entry: entry.stat().st_mtime)
        for entry in entries[:entries_to_remove]:
            logger.debug("Removing ghostty cache entry: %s", entry.name)
            shutil.rmtree(entry)

    def _prune_build_cache(self) -> None:
        """Remove old cached builds to stay within size limit.

        Removes the oldest builds when the total count exceeds the configured
        limit. Uses filesystem modification time to determine age.

        """
        if not self.build_cache.exists():
            return

        cached_builds = [
            d
            for d in self.build_cache.iterdir()
            if d.is_dir() and (d / "bin" / "nvim").exists()
        ]

        if len(cached_builds) <= self.build_cache_size_limit:
            return

        builds_to_remove = len(cached_builds) - self.build_cache_size_limit
        logger.debug(
            "Cache size limit exceeded (%d > %d), removing %d oldest builds",
            len(cached_builds),
            self.build_cache_size_limit,
            builds_to_remove,
        )

        cached_builds.sort(key=lambda d: d.stat().st_mtime)
        for build_dir in cached_builds[:builds_to_remove]:
            logger.debug("Removing cached build: %s", build_dir.name)
            shutil.rmtree(build_dir)
