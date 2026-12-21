"""Tests for NeovimBuilder class and related functions."""

import os
import re
import shutil
import subprocess
from dataclasses import dataclass, field
from pathlib import Path

import pytest

from nvim_manager import neovim_builder
from nvim_manager.neovim_builder import (
    NeovimBuilder,
    NeovimCompileError,
    _copy_ghostty,
    _is_network_failure,
    _store_ghostty,
)

GHOSTTY_SHA256 = "e6bc7f1299b57c74c61fbf8d8a05cc102974d0a848731dae568bb7a362eee570"


def make_source(
    source_dir: Path,
    ghostty_sha256: str | None = GHOSTTY_SHA256,
    build_ghostty: str = "set(GHOSTTY_ZIG_BUILD_FLAGS -Dcpu=baseline)\n",
) -> Path:
    """Create the cmake.deps part of a Neovim source tree, with ghostty unless its hash is None."""
    cmake_dir = source_dir / "cmake.deps" / "cmake"
    cmake_dir.mkdir(parents=True)
    deps = [
        "LUAJIT_URL https://github.com/luajit/luajit/archive/abc.tar.gz",
        "LUAJIT_SHA256 1d6a2b0bd5f1d0bd5e4d2c4f1e1bd3e3b6c1c8f6f3a2b0c9d8e7f6a5b4c3d2e1",
        "",
        "# NOTE: Also update the find_package() call if bumping the minimum.",
    ]
    if ghostty_sha256 is not None:
        deps += [
            "GHOSTTY_URL https://release.files.ghostty.org/libghostty-vt/1.1.0/libghostty-vt-1.1.0.tar.gz",
            f"GHOSTTY_SHA256 {ghostty_sha256}",
        ]
        (cmake_dir / "BuildGhostty.cmake").write_text(build_ghostty)
    (source_dir / "cmake.deps" / "deps.txt").write_text("\n".join(deps) + "\n")
    return source_dir


def make_deps_prefix(deps_prefix: Path, library: str = "libghostty-vt") -> Path:
    """Create a deps prefix holding libghostty-vt as its install step lays it out."""
    headers = deps_prefix / "include" / "ghostty"
    (headers / "vt").mkdir(parents=True)
    (headers / "vt.h").write_text("vt.h")
    (headers / "vt" / "key.h").write_text("key.h")
    lib = deps_prefix / "lib"
    lib.mkdir(exist_ok=True)
    (lib / "libghostty-vt.a").write_text(library)
    (lib / "libghostty-vt.so.1.1.0").write_text(library)
    return deps_prefix


def make_entry(deps_cache: Path, name: str, mtime: int) -> Path:
    """Create a ghostty cache entry holding libghostty-vt, last modified at mtime."""
    entry = make_deps_prefix(deps_cache / name)
    os.utime(entry, (mtime, mtime))
    return entry


def parse_definitions(options: list[str]) -> dict[str, str]:
    """Collect the ``-D NAME=VALUE`` and ``-DNAME=VALUE`` cache definitions of cmake options."""
    definitions = {}
    arguments = iter(options)
    for argument in arguments:
        option = f"-D{next(arguments)}" if argument == "-D" else argument
        if option.startswith("-D"):
            name, _, value = option.removeprefix("-D").partition("=")
            definitions[name] = value
    return definitions


@dataclass
class FakeToolchain:
    """Stand-in for zig and cmake behind ``run_command``.

    Stage 1 installs libghostty-vt into the deps prefix unless bundled ghostty is off.
    Stage 2 fails to configure without it, as FindGhostty does, and links its content
    into the installed ``nvim``.
    """

    zig_version: str | None = "0.17.1"
    fail_build: bool = False
    built_library: str = "libghostty-vt built from source"
    configured: dict[Path, tuple[Path, dict[str, str]]] = field(default_factory=dict)

    def __call__(
        self,
        args: list[str],
        cwd: Path | None = None,
        *,
        capture_output: bool = False,
    ) -> subprocess.CompletedProcess[str]:
        match args:
            case ["zig", "version"]:
                return self._zig(args)
            case ["cmake", "-S", source, "-B", build, *options]:
                self._configure(Path(source), Path(build), parse_definitions(options))
            case ["cmake", "--build", build]:
                self._build(args, Path(build))
            case ["cmake", "--install", build]:
                self._install(Path(build))
            case _:
                msg = f"unexpected command: {args}"
                raise ValueError(msg)
        return subprocess.CompletedProcess(args, 0, stdout="", stderr="")

    def _zig(self, args: list[str]) -> subprocess.CompletedProcess[str]:
        if self.zig_version is None:
            raise FileNotFoundError(2, "No such file or directory", "zig")
        return subprocess.CompletedProcess(
            args, 0, stdout=f"{self.zig_version}\n", stderr=""
        )

    def _configure(
        self, source: Path, build: Path, definitions: dict[str, str]
    ) -> None:
        if (
            source.name != "cmake.deps"
            and (source / "cmake.deps" / "cmake" / "BuildGhostty.cmake").exists()
        ):
            library = Path(definitions["DEPS_PREFIX"]) / "lib" / "libghostty-vt.a"
            if not library.exists():
                raise subprocess.CalledProcessError(
                    1,
                    ["cmake", "-S", str(source), "-B", str(build)],
                    stderr="Could NOT find Ghostty",
                )
        self.configured[build] = (source, definitions)

    def _build(self, args: list[str], build: Path) -> None:
        source, definitions = self.configured[build]
        if source.name == "cmake.deps":
            prefix = build / "usr"
            (prefix / "lib").mkdir(parents=True, exist_ok=True)
            (prefix / "lib" / "libluajit-5.1.a").write_text("luajit")
            if (source / "cmake" / "BuildGhostty.cmake").exists() and definitions.get(
                "USE_BUNDLED_GHOSTTY"
            ) != "OFF":
                make_deps_prefix(prefix, self.built_library)
            return
        if self.fail_build:
            raise subprocess.CalledProcessError(
                1, args, stderr="error: use of undeclared identifier 'foo'"
            )
        library = Path(definitions["DEPS_PREFIX"]) / "lib" / "libghostty-vt.a"
        (build / "nvim").write_text(library.read_text() if library.exists() else "")

    def _install(self, build: Path) -> None:
        _, definitions = self.configured[build]
        bin_dir = Path(definitions["CMAKE_INSTALL_PREFIX"]) / "bin"
        bin_dir.mkdir(parents=True)
        shutil.copy2(build / "nvim", bin_dir / "nvim")


@pytest.fixture
def toolchain(monkeypatch: pytest.MonkeyPatch) -> FakeToolchain:
    """Replace zig and cmake with a fake toolchain."""
    fake = FakeToolchain()
    monkeypatch.setattr(neovim_builder, "run_command", fake)
    return fake


@pytest.fixture
def builder(tmp_path: Path, toolchain: FakeToolchain) -> NeovimBuilder:
    """Create a builder whose caches live in tmp_path."""
    return NeovimBuilder(tmp_path / "builds", tmp_path / "deps", "neovim/neovim", 3)


@pytest.fixture
def source_dir(tmp_path: Path) -> Path:
    """Create a Neovim source tree that builds libghostty-vt."""
    return make_source(tmp_path / "source")


class TestIsNetworkFailure:
    """Test the _is_network_failure function."""

    def test_cmake_external_project_download_failure(self):
        """Test detection of a CMake ExternalProject download failure."""
        output = """
CMake Error at treesitter_vim-stamp/download-treesitter_vim.cmake:170 (message):
  Each download failed!

    error: downloading 'https://github.com/tree-sitter-grammars/tree-sitter-vim/archive/v0.8.1.tar.gz' failed
        status_code: 56
        status_string: "Failure when receiving data from the peer"
"""
        assert _is_network_failure(output) is True

    def test_connection_died_retry(self):
        """Test detection of a dropped HTTP/2 connection."""
        output = "REFUSED_STREAM, retrying a fresh connect\n\nConnection died, retrying a fresh connect (retry count: 1)\n"
        assert _is_network_failure(output) is True

    def test_dns_resolution_failure(self):
        """Test detection of a DNS resolution failure."""
        output = "curl: (6) Could not resolve host: github.com"
        assert _is_network_failure(output) is True

    def test_genuine_compile_error_is_not_network_failure(self):
        """Test that a real compilation error is not misclassified as network."""
        output = """
[42/120] Building C object src/nvim/CMakeFiles/nvim.dir/eval.c.o
FAILED: src/nvim/CMakeFiles/nvim.dir/eval.c.o
/usr/bin/cc ... -c ../src/nvim/eval.c
../src/nvim/eval.c:123:5: error: use of undeclared identifier 'foo'
"""
        assert _is_network_failure(output) is False

    def test_empty_output_is_not_network_failure(self):
        """Test that empty output is not classified as a network failure."""
        assert _is_network_failure("") is False


class TestGhosttyCacheDir:
    """Test NeovimBuilder._ghostty_cache_dir."""

    def test_commit_without_ghostty_needs_no_entry_and_no_zig(
        self, builder: NeovimBuilder, toolchain: FakeToolchain, tmp_path: Path
    ):
        toolchain.zig_version = None
        source = make_source(tmp_path / "old", ghostty_sha256=None)
        assert builder._ghostty_cache_dir(source) is None

    def test_entry_is_named_by_key_digest_in_deps_cache(
        self, builder: NeovimBuilder, source_dir: Path
    ):
        cache_dir = builder._ghostty_cache_dir(source_dir)
        assert cache_dir is not None
        assert cache_dir.parent == builder.deps_cache
        assert re.fullmatch(r"ghostty-[0-9a-f]{12}", cache_dir.name)

    def test_same_inputs_share_entry_across_source_dirs(
        self, builder: NeovimBuilder, source_dir: Path, tmp_path: Path
    ):
        other = make_source(tmp_path / "other")
        assert builder._ghostty_cache_dir(other) == builder._ghostty_cache_dir(
            source_dir
        )

    @pytest.mark.parametrize(
        "source_input",
        [
            pytest.param({"ghostty_sha256": "0" * 64}, id="ghostty-sha256"),
            pytest.param(
                {"build_ghostty": "set(GHOSTTY_ZIG_BUILD_FLAGS)\n"}, id="build-ghostty"
            ),
        ],
    )
    def test_entry_changes_with_source_input(
        self,
        builder: NeovimBuilder,
        source_dir: Path,
        tmp_path: Path,
        source_input: dict[str, str],
    ):
        other = make_source(tmp_path / "other", **source_input)
        assert builder._ghostty_cache_dir(other) != builder._ghostty_cache_dir(
            source_dir
        )

    def test_entry_changes_with_zig_version(
        self, builder: NeovimBuilder, toolchain: FakeToolchain, source_dir: Path
    ):
        before = builder._ghostty_cache_dir(source_dir)
        toolchain.zig_version = "0.17.2"
        assert builder._ghostty_cache_dir(source_dir) != before


class TestStoreGhostty:
    """Test _store_ghostty and copying a stored entry back with _copy_ghostty."""

    @pytest.fixture
    def deps_prefix(self, tmp_path: Path) -> Path:
        """Create a deps prefix holding a built libghostty-vt."""
        return make_deps_prefix(tmp_path / "built")

    @pytest.fixture
    def cache_dir(self, tmp_path: Path) -> Path:
        """Return a ghostty cache entry path that does not exist yet."""
        return tmp_path / "deps" / "ghostty-0123456789ab"

    def test_stored_entry_copies_back_headers_and_static_library(
        self, deps_prefix: Path, cache_dir: Path, tmp_path: Path
    ):
        _store_ghostty(deps_prefix, cache_dir)
        restored = tmp_path / "restored"

        _copy_ghostty(cache_dir, restored)

        assert (restored / "include" / "ghostty" / "vt.h").read_text() == "vt.h"
        assert (
            restored / "include" / "ghostty" / "vt" / "key.h"
        ).read_text() == "key.h"
        assert (restored / "lib" / "libghostty-vt.a").read_text() == "libghostty-vt"

    def test_stored_entry_omits_shared_library(
        self, deps_prefix: Path, cache_dir: Path
    ):
        _store_ghostty(deps_prefix, cache_dir)
        assert not (cache_dir / "lib" / "libghostty-vt.so.1.1.0").exists()

    def test_store_leaves_only_the_entry(self, deps_prefix: Path, cache_dir: Path):
        _store_ghostty(deps_prefix, cache_dir)
        assert list(cache_dir.parent.iterdir()) == [cache_dir]

    def test_store_keeps_entry_stored_first(
        self, deps_prefix: Path, cache_dir: Path, tmp_path: Path
    ):
        _store_ghostty(deps_prefix, cache_dir)

        _store_ghostty(make_deps_prefix(tmp_path / "second", "second"), cache_dir)

        assert (cache_dir / "lib" / "libghostty-vt.a").read_text() == "libghostty-vt"
        assert list(cache_dir.parent.iterdir()) == [cache_dir]

    def test_store_fails_when_entry_path_is_not_a_directory(
        self, deps_prefix: Path, cache_dir: Path
    ):
        cache_dir.parent.mkdir()
        cache_dir.write_text("")

        with pytest.raises(NotADirectoryError):
            _store_ghostty(deps_prefix, cache_dir)

    def test_failed_store_leaves_no_entry(self, deps_prefix: Path, cache_dir: Path):
        (deps_prefix / "lib" / "libghostty-vt.a").unlink()

        with pytest.raises(FileNotFoundError, match=r"libghostty-vt\.a"):
            _store_ghostty(deps_prefix, cache_dir)

        assert list(cache_dir.parent.iterdir()) == []


class TestCompileAndInstall:
    """Test the ghostty cache in NeovimBuilder._compile_and_install."""

    def test_miss_stores_built_library(
        self,
        builder: NeovimBuilder,
        toolchain: FakeToolchain,
        source_dir: Path,
        tmp_path: Path,
    ):
        builder._compile_and_install(
            source_dir, tmp_path / "build", tmp_path / "install"
        )
        cache_dir = builder._ghostty_cache_dir(source_dir)
        assert cache_dir is not None
        assert (
            cache_dir / "lib" / "libghostty-vt.a"
        ).read_text() == toolchain.built_library

    def test_hit_links_cached_library(
        self, builder: NeovimBuilder, source_dir: Path, tmp_path: Path
    ):
        cache_dir = builder._ghostty_cache_dir(source_dir)
        assert cache_dir is not None
        _store_ghostty(
            make_deps_prefix(tmp_path / "earlier", "cached libghostty-vt"), cache_dir
        )

        builder._compile_and_install(
            source_dir, tmp_path / "build", tmp_path / "install"
        )

        assert (
            tmp_path / "install" / "bin" / "nvim"
        ).read_text() == "cached libghostty-vt"

    def test_failed_build_stores_nothing(
        self,
        builder: NeovimBuilder,
        toolchain: FakeToolchain,
        source_dir: Path,
        tmp_path: Path,
    ):
        toolchain.fail_build = True
        with pytest.raises(NeovimCompileError, match="Build failed at step 4/5"):
            builder._compile_and_install(
                source_dir, tmp_path / "build", tmp_path / "install"
            )
        assert not builder.deps_cache.exists()

    def test_commit_without_ghostty_builds_without_cache(
        self, builder: NeovimBuilder, toolchain: FakeToolchain, tmp_path: Path
    ):
        toolchain.zig_version = None
        source = make_source(tmp_path / "old", ghostty_sha256=None)

        builder._compile_and_install(source, tmp_path / "build", tmp_path / "install")

        assert (tmp_path / "install" / "bin" / "nvim").exists()
        assert not builder.deps_cache.exists()


class TestPruneGhosttyCache:
    """Test pruning of the ghostty cache when NeovimBuilder stores an entry."""

    @pytest.mark.parametrize(
        "names_by_age",
        [
            pytest.param(
                [
                    "ghostty-aaaaaaaaaaaa",
                    "ghostty-bbbbbbbbbbbb",
                    "ghostty-cccccccccccc",
                ],
                id="oldest-first-by-name",
            ),
            pytest.param(
                [
                    "ghostty-cccccccccccc",
                    "ghostty-bbbbbbbbbbbb",
                    "ghostty-aaaaaaaaaaaa",
                ],
                id="oldest-last-by-name",
            ),
        ],
    )
    def test_miss_removes_least_recently_modified_entry_beyond_limit(
        self,
        builder: NeovimBuilder,
        source_dir: Path,
        tmp_path: Path,
        names_by_age: list[str],
    ):
        oldest, middle, newest = (
            make_entry(builder.deps_cache, name, mtime)
            for name, mtime in zip(names_by_age, [1_000, 2_000, 3_000], strict=True)
        )

        builder._compile_and_install(
            source_dir, tmp_path / "build", tmp_path / "install"
        )

        stored = builder._ghostty_cache_dir(source_dir)
        assert stored is not None
        assert stored.is_dir()
        assert not oldest.exists()
        assert middle.is_dir()
        assert newest.is_dir()

    def test_hit_keeps_its_entry_through_the_next_prune(
        self, builder: NeovimBuilder, source_dir: Path, tmp_path: Path
    ):
        cache_dir = builder._ghostty_cache_dir(source_dir)
        assert cache_dir is not None
        used = make_entry(builder.deps_cache, cache_dir.name, 1_000)
        unused = make_entry(builder.deps_cache, "ghostty-aaaaaaaaaaaa", 2_000)
        newest = make_entry(builder.deps_cache, "ghostty-bbbbbbbbbbbb", 3_000)
        builder._compile_and_install(
            source_dir, tmp_path / "hit-build", tmp_path / "hit-install"
        )

        next_source = make_source(
            tmp_path / "next", build_ghostty="set(GHOSTTY_ZIG_BUILD_FLAGS -j1)\n"
        )
        builder._compile_and_install(
            next_source, tmp_path / "miss-build", tmp_path / "miss-install"
        )

        assert used.is_dir()
        assert not unused.exists()
        assert newest.is_dir()

    def test_entries_being_assembled_are_neither_counted_nor_removed(
        self, builder: NeovimBuilder, source_dir: Path, tmp_path: Path
    ):
        assembling = make_entry(
            builder.deps_cache, "ghostty-cccccccccccc-x7k2p9q1", 1_000
        )
        older = make_entry(builder.deps_cache, "ghostty-aaaaaaaaaaaa", 2_000)
        newer = make_entry(builder.deps_cache, "ghostty-bbbbbbbbbbbb", 3_000)

        builder._compile_and_install(
            source_dir, tmp_path / "build", tmp_path / "install"
        )

        assert assembling.is_dir()
        assert older.is_dir()
        assert newer.is_dir()
