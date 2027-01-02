import unittest

from r4_streaming_report import summarize, timing


class StreamingTest(unittest.TestCase):
    def test_low_fps_uses_slowest_durations(self):
        result = timing([10] * 998 + [20, 30])
        self.assertEqual(result["low_1"], 1000 / 13)
        self.assertEqual(result["low_01"], 1000 / 30)
        self.assertRaises(ValueError, timing, [0])

    def test_scope_and_pinning(self):
        frames = [dict(frame_ms="10", device_frame="120")]
        log = """* [autotest] R4 frame=60 streaming=1 local_bytes=3145728
* [autotest] R4 frame=120 streaming=1 local_bytes=1048576
* [autotest] R4 details=1 pinned=1 streamed=0
* R4 texture streaming: 0 failures, 1 prefetched
~ [autotest] frames=1 errors=0 out=sample.csv
~ [autotest] RESULT: PASS"""
        result = summarize(log, frames, 1)
        self.assertEqual(result["status"], "PASS")
        self.assertEqual(result["local_max_mib"], 1)
        self.assertEqual(summarize(log, frames, 0)["status"], "FAIL")
        for old, new in [("pinned=1", "pinned=0"), ("streamed=0", "streamed=1"),
                         ("0 failures", "1 failures"), ("frame=120", "frame=180")]:
            self.assertEqual(summarize(log.replace(old, new), frames, 1)["status"], "FAIL")
