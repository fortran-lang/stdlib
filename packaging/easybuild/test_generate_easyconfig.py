#!/usr/bin/env python3
# SPDX-License-Identifier: MIT
"""Tests for the EasyBuild recipe generator."""

import io
import tarfile
import tempfile
import unittest
from pathlib import Path
from unittest.mock import patch

import generate_easyconfig


def archive_bytes(version="0.8.1"):
    stream = io.BytesIO()
    with tarfile.open(fileobj=stream, mode="w:gz") as archive:
        root = f"stdlib-{version}"
        for name, content in {
            "CMakeLists.txt": "project(fortran_stdlib)",
            "VERSION": version + "\n",
            "config/CMakeLists.txt": "",
            "src/CMakeLists.txt": "",
        }.items():
            data = content.encode()
            info = tarfile.TarInfo(f"{root}/{name}")
            info.size = len(data)
            archive.addfile(info, io.BytesIO(data))
    return stream.getvalue()


class GeneratorTests(unittest.TestCase):
    def test_validate_version(self):
        self.assertEqual(generate_easyconfig.validate_version("0.8.1"), "0.8.1")
        with self.assertRaises(ValueError):
            generate_easyconfig.validate_version("v0.8.1")

    def test_validate_toolchain(self):
        self.assertEqual(generate_easyconfig.validate_toolchain("GCC", "14.2.0"), ("GCC", "14.2.0"))
        self.assertEqual(generate_easyconfig.validate_toolchain("intel", "2024a"), ("intel", "2024a"))
        with self.assertRaises(ValueError):
            generate_easyconfig.validate_toolchain("intel toolchain", "2024a")

    def test_validate_blas_backend(self):
        self.assertEqual(generate_easyconfig.validate_blas_backend("mkl"), "mkl")
        with self.assertRaises(ValueError):
            generate_easyconfig.validate_blas_backend("openblas")

    def test_build_dependencies_use_gcccore(self):
        dependencies = generate_easyconfig.build_dependencies(
            "13.3.0", "3.29.3", "1.12.1", "3.2", "13.2.0")
        self.assertIn("('CMake', '3.29.3', '', ('GCCcore', '13.3.0'))", dependencies)
        self.assertIn("('Ninja', '1.12.1', '', ('GCCcore', '13.3.0'))", dependencies)
        self.assertIn("('fypp', '3.2', '', ('GCCcore', '13.2.0'))", dependencies)

    def test_validate_archive_rejects_version_mismatch(self):
        with self.assertRaises(ValueError):
            generate_easyconfig.validate_archive(archive_bytes("0.8.0"), "0.8.1")

    @patch.object(generate_easyconfig, "download_archive", return_value=(archive_bytes(), "unused"))
    def test_generate_renders_checksum_and_expected_settings(self, _download):
        template = Path(__file__).parent / "templates/stdlib.eb.in"
        with tempfile.TemporaryDirectory() as directory:
            path = generate_easyconfig.generate("0.8.1", "intel", "2024a", "mkl",
                                               "13.3.0", "3.29.3", "1.12.1", "3.2",
                                               "13.2.0", Path(directory), template)
            recipe = path.read_text(encoding="utf-8")
            self.assertEqual(path.name, "Fortran-stdlib-0.8.1-intel-2024a-MKL.eb")
            self.assertIn("version = '0.8.1'", recipe)
            self.assertIn("toolchain = {'name': 'intel', 'version': '2024a'}", recipe)
            self.assertIn("-DBLA_VENDOR=Intel10_64lp", recipe)
            self.assertIn("-DCMAKE_REQUIRE_FIND_PACKAGE_LAPACK=ON", recipe)
            self.assertIn("checksums = ['", recipe)
            self.assertIn("('fypp', '3.2', '', ('GCCcore', '13.2.0'))", recipe)
            self.assertIn("-DCMAKE_INSTALL_MODULEDIR=include", recipe)

    @patch.object(generate_easyconfig, "download_archive", return_value=(archive_bytes(), "unused"))
    def test_generate_does_not_overwrite_without_force(self, _download):
        template = Path(__file__).parent / "templates/stdlib.eb.in"
        with tempfile.TemporaryDirectory() as directory:
            output = Path(directory)
            generate_easyconfig.generate("0.8.1", "intel", "2024a", "mkl", "13.3.0",
                                         "3.29.3", "1.12.1", "3.2", "13.2.0", output, template)
            with self.assertRaises(FileExistsError):
                generate_easyconfig.generate("0.8.1", "intel", "2024a", "mkl", "13.3.0",
                                             "3.29.3", "1.12.1", "3.2", "13.2.0", output, template)


if __name__ == "__main__":
    unittest.main()
