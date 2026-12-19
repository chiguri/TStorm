import os
from pathlib import Path
import shlex
import shutil
import subprocess
import tempfile
import unittest


ROOT = Path(__file__).resolve().parents[1]
CC = shlex.split(os.environ.get("CC", "cc"))
CLI = ["dune", "exec", "bin/main.exe", "--"]


@unittest.skipUnless(shutil.which("dune") and CC and shutil.which(CC[0]), "requires dune and a C compiler")
class CodegenTest(unittest.TestCase):
    def generate(self, option, root, source):
        return subprocess.run(
            [*CLI, option, root, "-"], input=source, cwd=ROOT,
            text=True, capture_output=True, check=True,
        ).stdout

    def compile_and_run(self, source, harness, root="main_module", *, skeleton=False):
        with tempfile.TemporaryDirectory() as directory:
            directory = Path(directory)
            code = directory / "program.c"
            callbacks = directory / "callbacks.c"
            executable = directory / "program"
            code.write_text(self.generate("--emit-c", root, source), encoding="utf-8")
            if skeleton:
                harness = self.generate("--emit-skeleton", root, source)
                self.assertIn("must be available from 0ms", harness)
                self.assertIn("no earlier than 10ms", harness)
            callbacks.write_text(harness, encoding="utf-8")
            subprocess.run(
                [*CC, "-std=c99", "-pedantic", "-Wall", "-Wextra", "-Werror",
                 code, callbacks, "-o", executable],
                check=True,
            )
            subprocess.run([executable], check=True, timeout=5)

    def test_parent_and_child_interleave_at_one_logical_time(self):
        self.compile_and_run(
            """
module main_module in seed { 0ms } : Int out x { 10ms } : Int y { 10ms } : Int
newnode (x, y) = child(seed, b)
node b : Int = { 10ms => x + seed }

module child in a { 10ms } : Int b { 10ms } : Int out x { 10ms } : Int y { 10ms } : Int
node x : Int = { 10ms => a + 1 }
node y : Int = { 10ms => b + 1 }
""",
            """
#include <assert.h>
#include <stdbool.h>
#include <stdint.h>
extern bool tstorm_step(void);
static int reads, writes_x, writes_y;
static uint64_t elapsed;
void tstorm_wait_ms(uint64_t delay) { elapsed += delay; }
int tstorm_read_seed(void) { assert(elapsed == 10); ++reads; return 7; }
void tstorm_write_x(int x) { assert(x == 8); ++writes_x; }
void tstorm_write_y(int y) { assert(y == 16); ++writes_y; }
int main(void) {
    assert(tstorm_step() && elapsed == 10);
    assert(!tstorm_step());
    assert(reads == 1 && writes_x == 1 && writes_y == 1);
}
""",
        )

    def test_state_reset_and_retained_shared_value(self):
        self.compile_and_run(
            """
module main_module in out observed { 3ms } : Int init a
state a {
  shared node saved : Int = { 1ms => 1 }
  newnode (x) = child()
  node observed : Int = { 3ms => x + saved }
  switch: { 5ms => b }
}
state b {
  node observed : Int = { 1ms => saved }
  switch: { 2ms => a }
}

module child in out value { 2ms } : Int
node counter : Int = { 2ms => 7; 1ms * @n + 3ms => counter@last + 1 }
node value : Int = { 1ms * @n + 2ms => counter }
""",
            """
#include <assert.h>
#include <stdbool.h>
#include <stdint.h>
extern bool tstorm_step(void);
static const uint64_t times[] = {3, 6, 10, 13};
static const int values[] = {9, 1, 9, 1};
static uint64_t elapsed;
static unsigned count;
void tstorm_wait_ms(uint64_t delay) { assert(delay > 0); elapsed += delay; }
void tstorm_write_observed(int value) {
    assert(count < 4 && elapsed == times[count] && value == values[count]);
    ++count;
}
int main(void) {
    while (count < 4) assert(tstorm_step());
}
""",
        )

    def test_first_match_last_value_and_timing_sets(self):
        self.compile_and_run(
            """
module main_module in out result { 10ms } : Int
node x : Int = {
  1ms => 1
  10ms => 3
  (10ms * @n + 0ms) but not(0ms or 20ms) => x@last + 1
}
node result : Int = {
  10ms => x
  (10ms * @n + 10ms) and (15ms * @n + 15ms) => x@last * 10 + x
}
""",
            """
#include <assert.h>
#include <stdbool.h>
#include <stdint.h>
extern bool tstorm_step(void);
static uint64_t elapsed;
static int count;
void tstorm_wait_ms(uint64_t delay) { elapsed += delay; }
void tstorm_write_result(int value) {
    if (count++ == 0) assert(elapsed == 10 && value == 3);
    else assert(elapsed == 30 && value == 34);
}
int main(void) {
    while (elapsed < 30) assert(tstorm_step());
    assert(count == 2);
}
""",
        )

    def test_link_with_generated_skeleton_and_stop_after_last_event(self):
        self.compile_and_run(
            """
module main_module in sensor { 0ms } : Int out result { 10ms } : Int
node result : Int = { 10ms => sensor + 0008 }
""",
            "",
            skeleton=True,
        )
