import unittest

from tom_llm_annotation.metrics.syntax_common import aggregate_chapter_metrics, chunk_metrics, sentence_metrics


class SyntaxMetricTests(unittest.TestCase):
    def test_word_based_mdd_excludes_punctuation(self):
        metrics = sentence_metrics(
            ["The", "cat", "slept", "."],
            [1, 2, 2, 2],
            [False, False, False, True],
        )
        self.assertEqual(metrics["num_words"], 3)
        self.assertEqual(metrics["n_dependency_edges"], 2)
        self.assertEqual(metrics["mean_dependency_distance"], 1.0)
        self.assertEqual(metrics["max_tree_depth"], 3)

    def test_chunk_and_chapter_legacy_averages(self):
        first = chunk_metrics([sentence_metrics(["A", "runs"], [1, 1], [False, False])])
        second = chunk_metrics([sentence_metrics(["The", "cat", "sleeps"], [1, 2, 2], [False, False, False])])
        rows = [
            {"language": "english", "batch_id": "batch001", "sample_id": "x", "filename": "x.txt", "source": "test", "relative_path": "x", "backend": "spacy", "parser_model": "test", "parser_model_version": "1", "metric_definition_version": "v", "num_chunks": 2, "chunk_id": 1, "chunk_boundary_type": "sentence_boundary", "parse_status": "ok", **first},
            {"language": "english", "batch_id": "batch001", "sample_id": "x", "filename": "x.txt", "source": "test", "relative_path": "x", "backend": "spacy", "parser_model": "test", "parser_model_version": "1", "metric_definition_version": "v", "num_chunks": 2, "chunk_id": 2, "chunk_boundary_type": "document_end", "parse_status": "ok", **second},
        ]
        chapter = aggregate_chapter_metrics(rows)
        self.assertEqual(chapter["n_chunks_ok"], 2)
        self.assertEqual(chapter["mean_dependency_distance"], 1.0)
        self.assertEqual(chapter["avg_sentence_length"], 2.5)


if __name__ == "__main__":
    unittest.main()
