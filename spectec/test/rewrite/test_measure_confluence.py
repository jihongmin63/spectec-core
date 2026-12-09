#!/usr/bin/env python3
import tempfile
import unittest
from pathlib import Path
from measure_confluence import verdict_fields

class VerdictTests(unittest.TestCase):
    def test_valid(self):
        self.assertEqual(verdict_fields('f\tYES\tYES\t1.2\n','f','COMPLETED'), ['f','YES','YES','1.2'])
    def test_incomplete(self):
        for text in ['', '\n', 'f\tYES', 'g\tYES\tYES\t1.2\n', 'f\tYES\tYES\t1.2\nextra']:
            with self.subTest(text=text):
                self.assertEqual(verdict_fields(text,'f','RSS_LIMIT'), ['f','RSS_LIMIT','-','-'])
    def test_completed_without_verdict(self):
        self.assertEqual(verdict_fields('','f','COMPLETED'), ['f','INVALID_VERDICT','-','-'])

if __name__ == '__main__': unittest.main()
