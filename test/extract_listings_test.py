import importlib.util
from pathlib import Path
import unittest

spec = importlib.util.spec_from_file_location(
    "extract_listings", Path(__file__).resolve().parents[1] / "tools" / "extract_listings.py"
)
extractor = importlib.util.module_from_spec(spec)
spec.loader.exec_module(extractor)


class ExtractListingsTest(unittest.TestCase):
    def test_line_numbers_and_continuations(self):
        source = (
            "prose\n\\begin{lstlisting}[caption={Example}]\nmodule m in out\n"
            "\\end{lstlisting}\nprose\n\\begin{lstlisting}\n"
            "node x : Int = { 1ms => 0 }\n\\end{lstlisting}\n"
        )
        result = extractor.extract(source).splitlines()
        self.assertEqual(len(result), len(source.splitlines()))
        self.assertEqual(result[2], "module m in out")
        self.assertEqual(result[6], "node x : Int = { 1ms => 0 }")
        self.assertEqual(result[0], "")
        skipped = extractor.extract(source, skip_first_listing=True).splitlines()
        self.assertEqual(len(skipped), len(result))
        self.assertEqual(skipped[2], "")
        self.assertEqual(skipped[6], result[6])

    def test_explicit_unit_conversion(self):
        source = "\\begin{lstlisting}\n60s 2 s 3ms 4us sensor1s 1second\n\\end{lstlisting}\n"
        self.assertIn("60s 2 s", extractor.extract(source))
        self.assertIn("60000ms 2000ms 3ms 4us sensor1s 1second", extractor.extract(source, True))

    def test_malformed_environments(self):
        for source in ["no code", "\\begin{lstlisting}\n", "\\end{lstlisting}\n",
                       "\\begin{lstlisting}\n\\begin{lstlisting}\n"]:
            with self.subTest(source=source), self.assertRaises(ValueError):
                extractor.extract(source)


if __name__ == "__main__":
    unittest.main()
