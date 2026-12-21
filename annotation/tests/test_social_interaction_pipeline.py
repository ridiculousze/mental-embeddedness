
import os
import tempfile
import unittest
from pathlib import Path
from unittest.mock import patch

import pandas as pd

from tom_llm_annotation.pipelines.run_social_interaction import run, validate_scale_score


class FakeResponse:
    def __init__(self, text):
        self.text = text


class FakeClient:
    def complete(self, prompt, **kwargs):
        return FakeResponse('{"scale_score": 5}')


class SocialInteractionPipelineTests(unittest.TestCase):
    def test_score_validation(self):
        self.assertEqual(validate_scale_score({"scale_score": 1}), 1)
        self.assertEqual(validate_scale_score({"scale_score": "7"}), 7)
        with self.assertRaises(ValueError):
            validate_scale_score({"scale_score": 0})
        with self.assertRaises(ValueError):
            validate_scale_score({"scale_score": 3.5})
        with self.assertRaises(ValueError):
            validate_scale_score({"wrong_field": 5})

    def test_run_writes_compact_chunks_and_chapter_mean(self):
        with tempfile.TemporaryDirectory() as directory:
            directory_path = Path(directory)
            raw_path = directory_path / "chapter.txt"
            raw_path.write_text("Alice spoke to Bob. Bob replied to Alice.", encoding="utf-8")
            sample_path = directory_path / "english_batch001_sampled_chapters.csv"
            pd.DataFrame([{
                "sample_id": "chapter",
                "file_name": "chapter.txt",
                "source": "test",
                "relative_path": str(raw_path),
            }]).to_csv(sample_path, index=False)
            prompt_path = directory_path / "social_prompt.txt"
            prompt_path.write_text('Story:{story}\nReturn JSON.', encoding="utf-8")
            config = {
                "language": "english",
                "batch_id": "batch001",
                "model": {"name": "fake-model", "max_workers": 2},
                "paths": {
                    "sample_info": str(sample_path),
                    "checkpoint_dir": str(directory_path / "interim" / "english" / "checkpoints"),
                    "output_dir": str(directory_path / "processed" / "english"),
                    "final_dir": str(directory_path / "final" / "english"),
                },
                "chunking": {"unit": "word", "size": 500, "tolerance": 100},
                "prompts": {"social_interaction": str(prompt_path), "social_interaction_version": "test-v1"},
                "social_interaction": {"num_runs": 1, "chapter_workers": 1, "calls_per_second": None},
            }

            previous_directory = os.getcwd()
            os.chdir(directory)
            try:
                with patch("tom_llm_annotation.pipelines.run_social_interaction.build_llm_client", return_value=FakeClient()):
                    chunks_path, chapters_path = run(
                        config,
                        limit=None,
                        runs=1,
                        workers=1,
                        chapter_workers=1,
                        calls_per_second=None,
                        max_retries=1,
                        config_path="test.yaml",
                    )
            finally:
                os.chdir(previous_directory)

            chunks = pd.read_csv(chunks_path)
            chapters = pd.read_csv(chapters_path)
            self.assertEqual(len(chunks), 1)
            self.assertNotIn("raw_response", chunks.columns)
            self.assertEqual(chunks.loc[0, "scale_score"], 5)
            self.assertEqual(chapters.loc[0, "social_interaction_score_mean"], 5.0)
            self.assertEqual(chapters.loc[0, "parse_status"], "ok")
            errors_path = Path(str(chunks_path).replace("_chunks.csv", "_errors.csv"))
            self.assertTrue(errors_path.exists())
            self.assertTrue(list((directory_path / "reports" / "batch_logs").glob("*_run-metadata.json")))


if __name__ == "__main__":
    unittest.main()
