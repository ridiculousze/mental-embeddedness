import unittest

from tom_llm_annotation.chunking import chunk_records_for_config, chunk_text_for_config


class ChunkingTests(unittest.TestCase):
    def test_word_chunk_text_matches_records(self):
        text = "One two three. Four five six."
        config = {"unit": "word", "size": 3, "tolerance": 1}
        records = chunk_records_for_config(text, config)
        self.assertEqual(chunk_text_for_config(text, config), [record.text for record in records])
        self.assertEqual(records[0].boundary_type, "sentence_boundary")

    def test_character_chunks_label_forced_boundaries(self):
        records = chunk_records_for_config("abcdefghij", {"unit": "character", "size": 4, "tolerance": 1})
        self.assertEqual([record.text for record in records], ["abcd", "efgh", "ij"])
        self.assertEqual(records[0].boundary_type, "forced_boundary")
        self.assertEqual(records[-1].boundary_type, "document_end")


if __name__ == "__main__":
    unittest.main()
