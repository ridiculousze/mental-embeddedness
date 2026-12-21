
import os
import tempfile
import unittest
from pathlib import Path
from unittest.mock import patch

import pandas as pd

from tom_llm_annotation.metrics.syntax_common import chunk_metrics, sentence_metrics
from tom_llm_annotation.pipelines.run_linguistic_complexity import batch_plan, expected_chapter_output_path, run


class FakeProcessor:
    def metadata(self):
        return {
            "backend": "fake",
            "parser_model": "fake-parser",
            "parser_model_version": "1",
            "parser_package": "fake",
            "parser_package_version": "1",
        }

    def analyze_chunk(self, text):
        return chunk_metrics([
            sentence_metrics(["A", "runs", "."], [1, 1, 1], [False, False, True])
        ])


class LinguisticPipelineTests(unittest.TestCase):
    def test_run_writes_chunk_chapter_checkpoint_and_metadata(self):
        with tempfile.TemporaryDirectory() as directory:
            directory_path = Path(directory)
            raw_path = directory_path / "chapter.txt"
            raw_path.write_text("A runs.", encoding="utf-8")
            sample_path = directory_path / "english_batch001_sampled_chapters.csv"
            pd.DataFrame([
                {
                    "language": "english",
                    "batch_id": "batch001",
                    "sample_id": "chapter",
                    "file_name": "chapter.txt",
                    "source": "test",
                    "relative_path": str(raw_path),
                }
            ]).to_csv(sample_path, index=False)

            config = {
                "language": "english",
                "batch_id": "batch001",
                "paths": {
                    "sample_info": str(sample_path),
                    "checkpoint_dir": str(directory_path / "interim" / "english" / "checkpoints"),
                    "output_dir": str(directory_path / "processed" / "english"),
                    "final_dir": str(directory_path / "final" / "english"),
                },
                "chunking": {"unit": "word", "size": 500, "tolerance": 100},
                "syntactic_complexity": {
                    "backend": "fake",
                    "parser_model": "fake-parser",
                    "metric_definition_version": "test-v1",
                    "workers": 1,
                },
            }

            previous_directory = os.getcwd()
            os.chdir(directory)
            try:
                with patch("tom_llm_annotation.pipelines.run_linguistic_complexity.build_processor", return_value=FakeProcessor()):
                    chunks_path, chapters_path = run(config, workers=1, config_path="test.yaml")
            finally:
                os.chdir(previous_directory)

            chunk_df = pd.read_csv(chunks_path)
            chapter_df = pd.read_csv(chapters_path)
            self.assertEqual(len(chunk_df), 1)
            self.assertEqual(len(chapter_df), 1)
            self.assertEqual(chapter_df.loc[0, "parse_status"], "ok")
            self.assertEqual(chapter_df.loc[0, "mean_dependency_distance"], 1.0)
            self.assertEqual(chapter_df.loc[0, "max_tree_depth"], 2.0)
            self.assertTrue((directory_path / "interim" / "english" / "syntactic_complexity" / "checkpoints").exists())
            self.assertTrue(list((directory_path / "reports" / "batch_logs").glob("*_run-metadata.json")))

    def test_batch_plan_requires_complete_chapter_output(self):
        with tempfile.TemporaryDirectory() as directory:
            directory_path = Path(directory)
            sample_dir = directory_path / "samples" / "english"
            sample_dir.mkdir(parents=True)
            sample_path = sample_dir / "english_batch001_sampled_chapters.csv"
            pd.DataFrame([
                {"sample_id": "one", "file_name": "one.txt", "source": "test", "relative_path": "one.txt"},
                {"sample_id": "two", "file_name": "two.txt", "source": "test", "relative_path": "two.txt"},
            ]).to_csv(sample_path, index=False)
            config = {
                "language": "english",
                "batch_id": "batch001",
                "paths": {
                    "sample_info": str(sample_path),
                    "final_dir": str(directory_path / "final" / "english"),
                },
                "syntactic_complexity": {"backend": "fake", "parser_model": "fake", "metric_definition_version": "v"},
            }
            chapter_path = expected_chapter_output_path(config, "batch001")
            chapter_path.parent.mkdir(parents=True)
            pd.DataFrame([{"sample_id": "one", "parse_status": "partial"}]).to_csv(chapter_path, index=False)
            self.assertEqual(batch_plan(config)["partial_batches"], ["batch001"])

            pd.DataFrame([
                {"sample_id": "one", "parse_status": "ok"},
                {"sample_id": "two", "parse_status": "ok"},
            ]).to_csv(chapter_path, index=False)
            self.assertEqual(batch_plan(config)["completed_batches"], ["batch001"])


if __name__ == "__main__":
    unittest.main()
