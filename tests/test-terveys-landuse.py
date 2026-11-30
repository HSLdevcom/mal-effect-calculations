"""Run: python tests/test-terveys-landuse.py"""

import importlib.util
from pathlib import Path
import shlex
import sys
import unittest
from unittest.mock import patch

import pandas


ROOT = Path(__file__).resolve().parents[1]
spec = importlib.util.spec_from_file_location(
    "terveys", ROOT / "scripts/terveysmittarit/terveys.py")
terveys = importlib.util.module_from_spec(spec)
spec.loader.exec_module(terveys)

SHEETS = ("INPUT_H41_2045_ve0", "INPUT_H41_2045_suunnitelma",
          "INPUT_H41_2045_tavoiteverkko")
EXPECTED = {
    "terveys_perusajot.xlsx": (
        "2045_vertailupohja_cco45", "2045_suunnitelma_cco45",
        "2045_tavoiteverkko_cco45"),
    "terveys_tieverkko.xlsx": (
        "2045_ve2_laajeneva_cco45",
        "2045_suunnitelma_ruuhkainen_tieverkko_cco45",
        "2045_ve2_laajeneva_cco45"),
    "terveys_taantuva.xlsx": (
        "2045_ve3_hidastuva_cco23", "2045_suunnitelma_taantuva_cco23",
        "2045_ve3_hidastuva_cco23"),
    "terveys_joukkoliikenne.xlsx": (
        "2045_vertailupohja_ruuhkainen_joukkoliikenne_cco23",
        "2045_tavoiteverkko_ruuhkainen_joukkoliikenne_cco23",
        "2045_tavoiteverkko_ruuhkainen_joukkoliikenne_cco23"),
}


class HealthLanduseTests(unittest.TestCase):
    def test_batch_and_default_metadata_use_correct_forecasts(self):
        metadata = pandas.read_csv(ROOT / "scenarios.tsv", sep="\t", comment="#")
        commands = (ROOT / "scripts/terveysmittarit/terveys_batch.txt").read_text(
            encoding="utf-8").splitlines()
        seen = set()
        for command in commands:
            if not command.strip() or command.startswith("#"):
                continue
            args = shlex.split(command)
            self.assertEqual(args[0], "python", "Unexpected executable batch line")
            with patch.object(sys, "argv", args[1:]), patch.object(
                    terveys, "write_workbook") as write:
                terveys.main()
            _, output, _, _, scenarios, overrides, _ = write.call_args.args
            seen.add(output.name)
            with self.subTest(workbook=output.name):
                expected = EXPECTED[output.name]
                for sheet, forecast in zip(SHEETS, expected):
                    folder = scenarios[sheet]
                    defaults = metadata.loc[metadata.results == folder, "forecast"].unique()
                    self.assertEqual(list(defaults), [forecast])
                    self.assertEqual(overrides[folder], forecast)
                self.assertEqual(scenarios["INPUT_H41_2023"], "Nykytila_2023_H51")
                if output.name == "terveys_joukkoliikenne.xlsx":
                    self.assertEqual(scenarios[SHEETS[1]], scenarios[SHEETS[2]])
                    for forecast in set(expected):
                        for extension in ("pop", "wrk"):
                            files = list((ROOT / "scenarios" / forecast).glob(
                                f"*.{extension}"))
                            self.assertEqual(len(files), 1)
                            self.assertIn("maksimikasvu", files[0].name)
        self.assertEqual(seen, set(EXPECTED))


if __name__ == "__main__":
    unittest.main()
