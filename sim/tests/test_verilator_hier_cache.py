import json
from pathlib import Path
import sys
import tempfile
import unittest


sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import verilator_hier_cache as cache


class HierCacheTest(unittest.TestCase):
    def test_response_files_keep_only_root_and_hierarchical_wrappers(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            rtl = root / "rtl"
            mdir = root / "obj"
            rtl.mkdir()
            mdir.mkdir()
            (mdir / "VChild").mkdir()

            child_args = mdir / "VChild__hierCMakeArgs.f"
            child_args.write_text(
                "\n".join(
                    [
                        "--cc",
                        "--prefix VChild",
                        "--top-module Child",
                        "--hierarchical-child 2",
                        '"--make" "cmake"',
                    ]
                )
                + "\n"
            )
            top_args = mdir / "VTop__hierCMakeArgs.f"
            top_args.write_text(
                "\n".join(
                    [
                        "--top-module Top",
                        "--prefix VTop",
                        '"--make" "cmake"',
                    ]
                )
                + "\n"
            )
            hier_plan = mdir / "VTop.cmake"
            hier_plan.write_text(
                f'set(VTop_USER_CLASSES "{root / "main.cpp"}")\n'
                f"verilate(VChild PREFIX VChild TOP_MODULE Child DIRECTORY {mdir / 'VChild'} "
                f"SOURCES {rtl / 'Unrelated.sv'} {rtl / 'verification/assert/Child_Assert.sv'} "
                f"{rtl / 'Child.sv'} VERILATOR_ARGS -f {child_args} -CFLAGS -fPIC)\n"
                f"verilate(VTop PREFIX VTop TOP_MODULE Top DIRECTORY {mdir} "
                f"SOURCES {mdir / 'VChild/Child.sv'} {rtl / 'Unrelated.sv'} "
                f"{rtl / 'Top.sv'} VERILATOR_ARGS -f {top_args})\n"
            )

            units = cache.discover_units(hier_plan)
            by_module = {unit.module: unit for unit in units}
            child_cache = by_module["Child"].cached_args.read_text().splitlines()
            top_cache = by_module["Top"].cached_args.read_text().splitlines()

            self.assertIn(str(rtl / "Child.sv"), child_cache)
            self.assertNotIn(str(rtl / "Unrelated.sv"), child_cache)
            self.assertNotIn(str(rtl / "verification/assert/Child_Assert.sv"), child_cache)
            self.assertIn("+libext+.sv", child_cache)
            self.assertIn("--MP", child_cache)
            self.assertIn("gmake", child_cache)
            self.assertIn(str(mdir / "VChild/Child.sv"), top_cache)
            self.assertIn(str(rtl / "Top.sv"), top_cache)
            self.assertIn(str(root / "main.cpp"), top_cache)
            self.assertEqual(by_module["Top"].wrapper_prefixes, frozenset({"VChild"}))

    def test_cache_uses_dependency_contents(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            mdir = root / "VBlock"
            mdir.mkdir()
            raw_args = root / "VBlock__hierCMakeArgs.f"
            raw_args.write_text(
                "--prefix VBlock\n--top-module Block\n--hierarchical-child 1\n--make cmake\n"
            )
            unit = cache._prepare_unit(
                raw_args,
                "Block",
                "VBlock",
                mdir,
                [str(root / "Block.sv")],
                frozenset(),
            )
            dependency = root / "Block.sv"
            dependency.write_text("module Block; endmodule\n")
            for output in unit.required_outputs:
                output.write_text("generated\n")
            output = unit.makefile
            digester = cache.ContentDigester()
            digest = digester.dependencies([dependency, unit.cached_args.resolve()])
            unit.metadata.write_text(
                json.dumps(
                    {
                        "version": cache.CACHE_VERSION,
                        "dependencies": [str(dependency)],
                        "outputs": [str(output)],
                        "digest": digest,
                    }
                )
            )

            self.assertTrue(cache._cache_state(unit, cache.ContentDigester())[0])
            dependency.write_text("module Block; wire changed; endmodule\n")
            reusable, reason = cache._cache_state(unit, cache.ContentDigester())
            self.assertFalse(reusable)
            self.assertEqual(reason, "dependency content changed")

    def test_cache_rejects_missing_required_model_output(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            mdir = root / "VBlock"
            mdir.mkdir()
            raw_args = root / "VBlock__hierCMakeArgs.f"
            raw_args.write_text(
                "--prefix VBlock\n--top-module Block\n--hierarchical-child 1\n--make cmake\n"
            )
            unit = cache._prepare_unit(
                raw_args,
                "Block",
                "VBlock",
                mdir,
                [str(root / "Block.sv")],
                frozenset(),
            )
            dependency = root / "Block.sv"
            dependency.write_text("module Block; endmodule\n")
            for output in unit.required_outputs:
                output.write_text("generated\n")
            digest = cache.ContentDigester().dependencies(
                [dependency, unit.cached_args.resolve()]
            )
            unit.metadata.write_text(
                json.dumps(
                    {
                        "version": cache.CACHE_VERSION,
                        "dependencies": [str(dependency)],
                        "outputs": [str(unit.makefile)],
                        "digest": digest,
                    }
                )
            )

            (mdir / "VBlock.h").unlink()
            reusable, reason = cache._cache_state(unit, cache.ContentDigester())
            self.assertFalse(reusable)
            self.assertEqual(reason, "generated output is missing")

    def test_verilation_cleanup_only_removes_compiler_artifacts(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            mdir = root / "VBlock"
            mdir.mkdir()
            raw_args = root / "VBlock__hierCMakeArgs.f"
            raw_args.write_text(
                "--prefix VBlock\n--top-module Block\n--hierarchical-child 1\n--make cmake\n"
            )
            unit = cache._prepare_unit(
                raw_args,
                "Block",
                "VBlock",
                mdir,
                [str(root / "Block.sv")],
                frozenset(),
            )
            generated = mdir / "VBlock_generated.cpp"
            generated.write_text("generated\n")
            for name in ("stale.o", "stale.d", "stale.gch"):
                (mdir / name).write_text("stale\n")
            unit.depfile.write_text("target: dependency\n")

            cache._remove_compiler_artifacts(unit)

            self.assertTrue(generated.is_file())
            self.assertTrue(unit.depfile.is_file())
            self.assertFalse((mdir / "stale.o").exists())
            self.assertFalse((mdir / "stale.d").exists())
            self.assertFalse((mdir / "stale.gch").exists())


if __name__ == "__main__":
    unittest.main()
