"""Exercise the release gate with isolated metadata and deliberate inconsistencies."""
import pathlib
import shutil
import subprocess
import tempfile
import os
import unittest

ROOT = pathlib.Path(__file__).resolve().parents[2]


class ReleaseCheckTests(unittest.TestCase):
    def setUp(self):
        self.temp = tempfile.TemporaryDirectory(prefix="jupwr-release-")
        self.addCleanup(self.temp.cleanup)
        self.root = pathlib.Path(self.temp.name)
        paths = [
            "packaging/scripts/release-check.sh", "client/common/jupwr.ts",
            "docker-compose.yaml", "docker/jamovi-Dockerfile",
            "packaging/scripts/macos/50-assemble-app.sh", "packaging/scripts/macos/55-relocate.sh",
            "packaging/scripts/macos/20-modules.sh", "packaging/scripts/windows/build.ps1",
            "packaging/scripts/windows/LOS-stat.nsi", "CHANGELOG.md", "packaging/MODULES.md", "version",
            "packaging/CHANNELS.md",
        ]
        for metadata in ROOT.glob("*/jamovi/0000.yaml"):
            description = metadata.parents[1] / "DESCRIPTION"
            if description.exists():
                paths.extend([metadata.relative_to(ROOT), description.relative_to(ROOT)])
        for path in paths:
            dest = self.root / path
            dest.parent.mkdir(parents=True, exist_ok=True)
            shutil.copyfile(ROOT / path, dest)
        # the gate reads the release line from git: a one-commit repo on this checkout's
        # branch (main or release/*), no remotes (no release/* to compare with) and no
        # .gitmodules (no submodules to fetch); a detached PR checkout uses the base branch
        branch = subprocess.run(["git", "-C", str(ROOT), "rev-parse", "--abbrev-ref", "HEAD"],
                                capture_output=True, text=True).stdout.strip()
        if branch in ("", "HEAD"):
            branch = os.environ.get("GITHUB_BASE_REF") or "main"
        git = ["git", "-C", str(self.root), "-c", "user.name=test", "-c", "user.email=test@example.com"]
        subprocess.run(git + ["init", "-q", "-b", branch], check=True)
        subprocess.run(git + ["add", "-A"], check=True)
        subprocess.run(git + ["commit", "-q", "-m", "fixture"], check=True)

    def run_check(self, *args):
        return subprocess.run(
            ["bash", str(self.root / "packaging/scripts/release-check.sh"), *args],
            capture_output=True, text=True, timeout=20,
            env={**os.environ, "JUPWR_SKIP_LICENSES": "1"},
        )

    def replace(self, path, old, new):
        target = self.root / path
        content = target.read_text()
        self.assertIn(old, content)
        target.write_text(content.replace(old, new))

    def test_metadata_passes_without_local_artifacts(self):
        result = self.run_check("--metadata-only")
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        self.assertNotEqual(self.run_check().returncode, 0)

    def test_stable_addition_in_larger_commit_requires_complete_head(self):
        def git(*args):
            subprocess.run(["git", "-c", "user.name=test", "-c", "user.email=test@example.com",
                            *args], cwd=self.root, check=True, capture_output=True)

        path = self.root / "example.txt"
        path.write_text("before\nafter\n")
        git("add", ".")
        git("commit", "-m", "base")
        git("checkout", "-b", "stable")
        full = "before\nfirst\nsecond\nafter\n"
        path.write_text(full)
        git("commit", "-am", "stable addition")
        git("update-ref", "refs/remotes/origin/release/1.0", "HEAD")
        git("checkout", "main")
        path.write_text(full.replace("second\n", ""))
        git("commit", "-am", "partial")
        path.write_text(full)
        git("add", ".")
        result = self.run_check("--metadata-only")
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("bez odpowiednika", result.stdout)
        (self.root / "extra.txt").write_text("extra")
        git("add", ".")
        git("commit", "-m", "complete and unrelated change")
        result = self.run_check("--metadata-only")
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        self.assertIn("obecna w HEAD", result.stdout)

    def test_docker_version_is_mandatory(self):
        self.replace("docker-compose.yaml", "image: los-stat/los-stat:", "image: jupwr/wrong:")
        self.assertNotEqual(self.run_check("--metadata-only").returncode, 0)

    def test_windows_version_is_mandatory(self):
        self.replace("packaging/scripts/windows/LOS-stat.nsi", '!define VERSION', '!define WRONG')
        self.assertNotEqual(self.run_check("--metadata-only").returncode, 0)

    def test_desktop_server_requires_stdin_slave(self):
        for name in ("macos/50-assemble-app.sh", "macos/55-relocate.sh", "windows/build.ps1"):
            path = "packaging/scripts/" + name
            for flag in ("--slave", "", "--stdin-slave --slave"):
                with self.subTest(script=name, flag=flag):
                    shutil.copyfile(ROOT / path, self.root / path)
                    self.replace(path, "--stdin-slave", flag)
                    result = self.run_check("--metadata-only")
                    self.assertEqual(result.returncode, 1, result.stdout + result.stderr)
                    self.assertIn(path + ": wymagany jeden JAMOVI_SERVER_CMD", result.stdout)
            shutil.copyfile(ROOT / path, self.root / path)

    def test_windows_server_command_accepts_crlf(self):
        path = self.root / "packaging/scripts/windows/build.ps1"
        path.write_bytes(path.read_text().replace("\n", "\r\n").encode())
        result = self.run_check("--metadata-only")
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)

    def test_module_lists_are_mandatory(self):
        self.replace("packaging/scripts/macos/20-modules.sh", "MODULES=(jmv ", "MODULES=(")
        self.assertNotEqual(self.run_check("--metadata-only").returncode, 0)

    def test_changelog_is_mandatory(self):
        (self.root / "CHANGELOG.md").write_text("")
        self.assertNotEqual(self.run_check("--metadata-only").returncode, 0)

    def test_module_versions_are_mandatory(self):
        self.replace("jCI/DESCRIPTION", "Version:", "Wrong:")
        self.assertNotEqual(self.run_check("--metadata-only").returncode, 0)

    def test_matrix_match_must_belong_to_the_module(self):
        self.replace("packaging/MODULES.md", "### jRISK", "### OtherModule")
        result = self.run_check("--metadata-only")
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("brak wiersza macierzy", result.stdout)


if __name__ == "__main__":
    unittest.main()
