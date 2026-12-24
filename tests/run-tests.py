#!/usr/bin/env python3
from __future__ import print_function

import argparse
import os
import subprocess
import re
import shlex
import pathlib
import platform
import sys
import threading
import traceback

from collections import defaultdict
from concurrent.futures import ThreadPoolExecutor, as_completed
from dataclasses import dataclass


@dataclass
class TestResult:
    test_subdir: str
    failures: list
    xfail: bool
    message: str

def indent(n,s):
    space = ' '*n
    s = space + s
    s = re.sub(r'\n', '\n'+space, s)
    return s

def debug(m):
    sys.stderr.write('DEBUG: ')
    sys.stderr.write(m)
    sys.stderr.write('\n')

def error(m):
    sys.stderr.write('ERROR: ')
    sys.stderr.write(m)
    sys.stderr.write('\n')

def get_precision(x):
    import re
    import math
    numeric_decimal_pattern = r"""
        [-+]? # optional sign
        (?:
            (?: \d* \. (\d+) ) # .1 .12 .123 etc 9.1 etc 98.1 etc
            |
            (?: \d+ \.? ) # 1. 12. 123. etc 1 12 123 etc
        )
        # followed by optional exponent part if desired
        (?: [Ee] [+-]? (\d+) ) ?
     """
    rx = re.compile(numeric_decimal_pattern, re.VERBOSE)
    m = re.match(rx, x)
    if m:
        dec = m.group(1)
        exp = m.group(2)
        if dec:
            dec = len(dec)
        else:
            dec = 0
        if exp:
            exp = int(exp)
        else:
            exp = 0
        prec = exp - dec
        # we need to account for rounding error here
        return math.pow(10,prec)*1.1
    else:
        raise ValueError("'{}' is not a number! Cannot get precision.".format(x))


class Program(object):
    def __init__(self,cmd):
        self.cmd = cmd
        self.name = cmd[0]
        self.exec_file = False
        self.likelihood_regex = r".*likelihood[ \t]*=[ \t]*([^ \t]+).*"
        self.extra_args = []

    def prefix(self):
        return "{}-".format(self.name)

    def control_file(self):
        return "{}command.txt".format(self.prefix())

    def cmdline(self, tester, test_subdir):
        test_dir = tester.dir_for_test(test_subdir)
        args_filename = os.path.join(test_dir,self.control_file())
        if self.exec_file:
            return self.cmd + self.extra_args + [args_filename]
        else:
            args = open(args_filename, 'r', encoding='utf-8').read()
            return self.cmd + shlex.split(args) + self.extra_args

    def stdin(self, tester, test_subdir):
        return ""

    def read_obtained_likelihood_(self, tester, test_subdir, pat, filename='output'):
        import re
        obtained_output = tester.read_obtained(test_subdir, filename)
        for line in obtained_output.splitlines():
            m = re.match(pat, line)
            if m:
                return m.group(1)
        return None

    def read_obtained_likelihood(self, tester, test_subdir):
        return self.read_obtained_likelihood_(tester, test_subdir, self.likelihood_regex)

class RevBayes(Program):
    def __init__(self, cmd):
        Program.__init__(self,cmd)
        self.name = "revbayes"
        self.exec_file = True
        self.likelihood_regex = r".*likelihood =[ \t]+([^ \t]+)( .*|$)"
        self.extra_args = ['--setOption','outputPrecision=17']

    def control_file(self):
        return "rb-command.Rev"

class Paup(Program):
    def __init__(self, cmd):
        Program.__init__(self,cmd)
        self.name = "paup"
        self.exec_file = True

    def control_file(self):
        return "paup-command.nex"

    def read_obtained_likelihood(self, tester, test_subdir):
        likelihood = Program.read_obtained_likelihood_(self, tester, test_subdir, r"-ln L *([^ \t]+).*")
        if likelihood is not None:
            likelihood = "-"+likelihood
        return likelihood

def splitCmd(cmd):
    for i in range(0,len(cmd)):
        if cmd[i].startswith('-'):
            return (cmd[0:i],cmd[i:])
    return (cmd,[])

class BAliPhy(Program):
    def __init__(self, cmd):
        (cmd1,cmd2) = splitCmd(cmd)
        Program.__init__(self, cmd1)
        self.name = "bali-phy"
        self.likelihood_regex = r".* likelihood = ([^ ]+) .*"
        self.extra_args = cmd2

    def prefix(self):
        return ""

    # Runner-supplied options are global BAli-Phy options, so place them before the test's arguments.
    # A run command then passes every control-file token after PROGRAM to the Haskell program.
    def cmdline(self, tester, test_subdir):
        test_dir = tester.dir_for_test(test_subdir)
        args_filename = os.path.join(test_dir, self.control_file())
        args = shlex.split(open(args_filename, 'r', encoding='utf-8').read())
        return self.cmd + self.extra_args + args

class IQTREE(Program):
    def __init__(self, cmd):
        Program.__init__(self,cmd)
        self.name = "iqtree"
        self.likelihood_regex = r"1. Initial log-likelihood: ([^ ]+)$"
        self.extra_args = ['--show-lh','-redo','-blmin','1.0e-100','-safe']

class raxml_ng(Program):
    def __init__(self, cmd):
        Program.__init__(self,cmd)
        self.name = "raxml-ng"
        self.likelihood_regex = r"Final LogLikelihood: ([^ ]+)$"
        self.extra_args = ['--loglh','--threads','1','--precision','16']


class PhyML(Program):
    def __init__(self, cmd):
        Program.__init__(self,cmd)
        self.name = "phyml"
        self.y = r". Log likelihood of the current tree: ([^ ]+)\$."
        self.likelihood_regex = r". Log likelihood of the current tree: ([^ ]+)\.$"
        self.extra_args = ['--leave_duplicates','-b','0','-o','n','--l_min','1.0e-100']

class hyphymp(Program):
    def __init__(self, cmd):
        Program.__init__(self, cmd)
        self.name = "hyphymp"
        self.likelihood_regex = r"Log Likelihood = ([^ ]+);"
        self.exec_file = True

    def control_file(self):
        return "hyphymp-command.hbl"


# Boost.JSON 1.93 writes 5e-01 where earlier versions wrote 5E-1. Keep the significand
# and all surrounding text intact when comparing JSON records and numeric TSV fields.
def normalize_exponents(line):
    number = r'([ \t]*-?[0-9]+(?:\.[0-9]+)?)[Ee]([+-]?[0-9]+)'
    if line.lstrip().startswith(('{', '[')):
        # Match quoted strings first so their contents cannot be mistaken for numbers.
        pattern = r'"(?:[^"\\]|\\.)*"|(?<=[:\[,])' + number + r'(?=\s*[,\]}])'
    elif '\t' in line:
        pattern = r'(?:^|(?<=\t))' + number + r'(?=\t|$)'
    else:
        return line

    def replace(match):
        if match[1] is None:
            return match[0]
        return match[1] + 'E' + str(int(match[2]))

    return re.sub(pattern, replace, line)


class Tester:
    def __init__(self, top_test_dir, data_dir, method, test_platform):
        self.top_test_dir = pathlib.Path(top_test_dir)
        self.data_dir = pathlib.Path(data_dir)
        self.method = method
        self.platform = test_platform
        self.NUM_TESTS = 0
        self.FAILED_TESTS = []
        self.XFAILED_TESTS = []
        self.process_lock = threading.Lock()
        self.processes = set()

    def dir_for_test(self, test_subdir):
        return self.top_test_dir / test_subdir

    def rundir_for_test(self, test_subdir):
        return self.top_test_dir / test_subdir

    # Most test directories have neither file. Read restrictions only when discovery finds one.
    def supports_platform(self, test_subdir, files):
        directory = self.dir_for_test(test_subdir)
        if 'only-on' in files and self.platform not in (directory / 'only-on').read_text().split():
            return False
        if 'skip-on' in files and self.platform in (directory / 'skip-on').read_text().split():
            return False
        return True

    # Discover all cases before execution and reject layouts that would run descendants twice.
    def get_test_dirs(self):
        test_dirs = []
        for root, dirs, files in os.walk(self.top_test_dir):
            if self.method.control_file() in files:
                path = os.path.relpath(root, self.top_test_dir)
                test_dirs.append((path, files))
        test_paths = {pathlib.Path(path) for path, files in test_dirs}
        for path in sorted(test_paths):
            for parent in path.parents:
                if parent in test_paths:
                    raise ValueError(
                        f"Nested tests are not allowed: '{self.top_test_dir / parent}' "
                        f"contains test '{self.top_test_dir / path}' "
                        f"({self.method.control_file()}).")
        return [path for path, files in reversed(test_dirs) if self.supports_platform(path, files)]

    def run_test_cmd(self,test_subdir):
        rundir = self.rundir_for_test(test_subdir)
        prefix = self.method.prefix() + "obtained-"
        obt_outf = rundir / (prefix + 'output')
        obt_errf = rundir / (prefix + 'error')
        obt_exitf = rundir / (prefix +'exit')

        cmd = self.method.cmdline(self, test_subdir)
        stdin = self.method.stdin(self, test_subdir)

        test_data_dir = rundir / 'data'
        if os.path.exists(test_data_dir) and os.path.islink(test_data_dir):
            os.unlink(test_data_dir)

        if os.path.exists(test_data_dir):
            raise RuntimeError(f"In test directory {rundir}, cannot make a symlink 'data' because 'data' already exists (and is not a symlink).")

        os.symlink(self.data_dir, test_data_dir)

        try:
            with obt_outf.open('w', encoding='utf-8') as obt_out:
                with obt_errf.open('w', encoding='utf-8') as obt_err:
    #            invocation = '"{}"'.format('" "'.join(cmd))
    #            debug('Running: ' + invocation + ' >"' + obt_outf + '" 2>"' + obt_errf + '" ; echo $? >"' + obt_exitf + '"')

                    # Make sure the test output doesn't depend on the terminal width.
                    env = os.environ.copy()
                    env["COLUMNS"] = "80"

                    p = subprocess.Popen(cmd, cwd=rundir, stdin=subprocess.PIPE, stdout=obt_out, stderr=obt_err, env=env)
                    with self.process_lock:
                        self.processes.add(p)
                    try:
                        p.communicate(input=stdin)
                        exit_code = p.wait()
                    finally:
                        with self.process_lock:
                            self.processes.discard(p)
                    with obt_exitf.open('w', encoding='utf-8') as obt_exit:
                        obt_exit.write('{e:d}\n'.format(e=exit_code))
        finally:
            if os.path.exists(test_data_dir) and os.path.islink(test_data_dir):
                os.unlink(test_data_dir)

    # Terminate subprocesses still supervised by parallel test workers.
    def terminate_processes(self):
        with self.process_lock:
            processes = list(self.processes)
        for process in processes:
            try:
                process.terminate()
            except OSError:
                pass

    def read_expected(self, test_subdir, name):
        test_dir = self.top_test_dir / test_subdir
        pathname = test_dir / name
        if not os.path.exists(pathname):
            if name == 'exit':
                return "0"
            else:
                return None
        return pathname.read_text(encoding='utf-8').rstrip()

    def read_obtained(self, test_subdir, name):
        rundir = self.rundir_for_test(test_subdir)
        prefix = self.method.prefix()+"obtained-"
        outputf   = rundir / (prefix+name)
        return outputf.read_text(encoding='utf-8').rstrip()

    def check_expected(self, test_subdir, name):
        expected = self.read_expected(test_subdir, name)
        if expected is None:
            return True

        expected_lines = set(expected.splitlines())
        obtained_lines = set(self.read_obtained(test_subdir, name).splitlines())
        if expected_lines.issubset(obtained_lines):
            return True
        if name != 'output' or not isinstance(self.method, BAliPhy):
            return False

        return set(map(normalize_exponents, expected_lines)).issubset(map(normalize_exponents, obtained_lines))

    def check_likelihood(self, test_subdir):
        import math

        expected_likelihood = self.read_expected(test_subdir, 'likelihood')

        if not expected_likelihood:
            return None

        obtained_likelihood = self.method.read_obtained_likelihood(self,test_subdir)

        if not obtained_likelihood:
            return "No likelihood found!"

        if expected_likelihood and obtained_likelihood:
            e = float(expected_likelihood);
            o = float(obtained_likelihood);
            diff = o - e

            # expect a relative precision of 1e-14
            prec = abs(e)*1.0e-14
            # but if the likelihood isn't specified that precisely, allow a bigger difference.
            prec = max(prec, get_precision(expected_likelihood))

            if abs(diff) < prec:
                return None
            else:
                rel_diff = abs(diff/e)
                return "likelihood error: absolute={}, relative={} (Got {} but expected {})".format(diff,rel_diff,obtained_likelihood,expected_likelihood)

    def test_xfail(self, test_subdir):
        filename1 = self.top_test_dir / test_subdir / self.method.name / 'xfail'
        filename2 = self.top_test_dir / test_subdir / 'xfail'
        return os.path.exists(filename1) or os.path.exists(filename2)

    def check_test_output(self,test_subdir):
        test_dir = self.top_test_dir /  test_subdir
        failures = []
        message = ""
        exit_test_failed = False
        if not self.check_expected(test_subdir, 'output'):
            failures.append('output')
        if not self.check_expected(test_subdir, 'error'):
            failures.append('error')
        if not self.check_expected(test_subdir, 'exit'):
            failures.append('exit')
            exit_test_failed = True
        likelihood_message = self.check_likelihood(test_subdir)
        if likelihood_message:
            message += likelihood_message
            failures.append('likelihood')

        if exit_test_failed:
            expected_exit = self.read_expected(test_subdir, 'exit')
            if expected_exit.rstrip() == "0":
                message = self.read_obtained(test_subdir, 'error').rstrip()
                if message == "":
                    message = self.read_obtained(test_subdir, 'output').rstrip()
#                message = "\n".join(message.splitlines()[-6:])
                message = message.lstrip()

        if (len(message) > 0):
            message = indent(5,message)

        xfail = self.test_xfail(test_subdir)

        return (failures,xfail,message)

    def perform_test(self, test_subdir):
        result = self.run_one_test(test_subdir)
        self.report_test_result(result)

    # Run one directory-local test without mutating aggregate reporting state.
    def run_one_test(self, test_subdir):
        self.run_test_cmd(test_subdir)
        failures,xfail,message = self.check_test_output(test_subdir)
        return TestResult(test_subdir, failures, xfail, message)

    # Record and print one completed result from the main reporting thread.
    def report_test_result(self, result):
        self.NUM_TESTS += 1

        print("Running {} test:".format(self.method.name),result.test_subdir," ",end="", flush=True)
        if not result.failures:
            print("... ok")
        else:
            if result.xfail:
                expected="(expected)"
                self.XFAILED_TESTS.append(result.test_subdir)
            else:
                self.FAILED_TESTS.append(result.test_subdir)
                expected=""
            print("... FAIL! {} {}".format(result.failures,expected))
            if result.message:
                message = result.message.rstrip('\n')+"\n"
                try:
                    print(message)
                # Some terminals don't support unicode
                except UnicodeEncodeError:
                    print(message.encode('ascii','replace'))

    # Run tests through a bounded worker pool while serializing their reports.
    def perform_tests(self, test_subdirs, jobs):
        if jobs == 1:
            for test_subdir in test_subdirs:
                self.perform_test(test_subdir)
            return

        executor = ThreadPoolExecutor(max_workers=jobs)
        futures = {executor.submit(self.run_one_test, test): test
                   for test in test_subdirs}
        try:
            for future in as_completed(futures):
                test_subdir = futures[future]
                try:
                    result = future.result()
                except Exception as exception:
                    message = ''.join(traceback.format_exception(
                        type(exception), exception, exception.__traceback__))
                    result = TestResult(test_subdir, ['harness'], False,
                                        message)
                self.report_test_result(result)
        except KeyboardInterrupt:
            for future in futures:
                future.cancel()
            self.terminate_processes()
            raise
        finally:
            executor.shutdown(wait=True, cancel_futures=True)

    def test_result_string(self, test_subdir):
        print("Running {} test:".format(self.method.name),test_subdir," ",file=sys.stderr)
        result = self.run_one_test(test_subdir)
        if result.xfail and result.failures:
            return 'XFAIL'
        elif result.failures:
            return 'FAIL'
        else:
            return 'PASS'

def uses_wine(cmd):
    return prog_name(cmd[0]) in ('wine', 'wine64', 'wine32')

def get_test_method(cmd):
    prog = prog_name(cmd[0])
    if uses_wine(cmd):
        prog = prog_name(cmd[1])

    if prog.startswith('bali-phy'):
        return BAliPhy(cmd)
    elif prog == 'rb' or prog.startswith('rb-'):
        return RevBayes(cmd)
    elif prog == 'paup':
        return Paup(cmd)
    elif prog == 'phyml':
        return PhyML(cmd)
    elif prog == 'iqtree':
        return IQTREE(cmd)
    elif prog == 'raxml-ng':
        return raxml_ng(cmd)
    elif prog.startswith('hyphy'):
        return hyphymp(cmd)
    else:
        print("I don't recognize program '{}' - cowardly refusing to run tests for it.".format(prog))
        exit(1)
    
def coverage_dict(top_test_dir, data_dir, progs, test_platform):
    coverage = defaultdict(dict)
    for prog in progs:
        method = get_test_method([prog])
        tester = Tester(top_test_dir, data_dir, method, test_platform)
        supported_tests = tester.get_test_dirs()
        for test in supported_tests:
            coverage[test][prog] = "X"
    return coverage

def results_dict(top_test_dir, data_dir, progs, test_platform):
    results = defaultdict(dict)
    for prog in progs:
        method = get_test_method([prog])
        tester = Tester(top_test_dir, data_dir, method, test_platform)
        supported_tests = tester.get_test_dirs()
        for test in supported_tests:
            results[test][prog] = tester.test_result_string(test)
    return results

def remove_prefix(s,prefix):
    return s[len(prefix):] if s.startswith(prefix) else s


def test_matrix_from_dict(results,progs):
    header = ["test"]+progs
    rows = [header]
    for test in results:
        testname = test
        testname = remove_prefix(testname, 'tests/')
        testname = remove_prefix(testname, 'likelihood/')
        row = [testname]
        for prog in progs:
            if prog in results[test]:
                row.append(results[test][prog])
            else:
                row.append("")
        rows.append(row)
    return rows


def print_test_matrix(rows):
    for row in rows:
        print(','.join(row))

def print_existing_tests(rows):
    for row in rows:
        if [ status for status in row[1:] if status == "X"]:
            print(row[0])

def prog_name(pathname):
    import re
    filename = os.path.basename(pathname)
    if filename[-4:] == ".exe":
        filename = filename[0:-4]
    return filename


# Require a strictly positive worker count for aggregate test execution.
def positive_job_count(value):
    try:
        jobs = int(value)
    except ValueError:
        raise argparse.ArgumentTypeError("must be an integer")
    if jobs < 1:
        raise argparse.ArgumentTypeError("must be at least one")
    return jobs


# Construct the documented command-line interface for test discovery and execution.
def build_argument_parser():
    parser = argparse.ArgumentParser(
        description="Run BAli-Phy directory-based golden tests.",
        epilog="""examples:
  %(prog)s run tests/haskell -j7 -- bali-phy --seed=0
  %(prog)s listdir tests/haskell bali-phy

The run and test commands require the tested program after `--`.
For each tested program, a test directory must not contain another test directory.
An optional only-on file beside command.txt lists the operating systems that run the test.
A skip-on file excludes the listed systems. Each file contains whitespace-separated names
such as linux, freebsd, darwin, or windows.""",
        formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument('--platform', metavar='OS',
                        help="operating system of the tested program (default: local OS, or windows under Wine)")
    commands = parser.add_subparsers(dest='command', required=True)

    run_parser = commands.add_parser(
        'run', help="run tests below an explicit root directory",
        description="Run and check every supported test below ROOT.",
        usage="%(prog)s [-h] [-j JOBS] ROOT -- PROGRAM [PROGRAM_ARGS...]",
        epilog="Program arguments must follow the `--` separator.")
    run_parser.add_argument('root', metavar='ROOT',
                            help="root directory containing tests")
    run_parser.add_argument('-j', '--jobs', type=positive_job_count,
                            default=1, metavar='JOBS',
                            help="run at most JOBS tests concurrently (default: 1)")

    test_parser = commands.add_parser(
        'test', help="run tests below the current directory",
        description="Run and check every supported test below the current directory.",
        usage="%(prog)s [-h] [-j JOBS] -- PROGRAM [PROGRAM_ARGS...]",
        epilog="Program arguments must follow the `--` separator.")
    test_parser.add_argument('-j', '--jobs', type=positive_job_count,
                             default=1, metavar='JOBS',
                             help="run at most JOBS tests concurrently (default: 1)")

    coverage_parser = commands.add_parser(
        'coverage', help="print a test-by-program coverage matrix",
        description="Show which tests below the current directory support each program.")
    coverage_parser.add_argument(
        'programs', nargs='+', metavar='PROGRAM',
        help="program executable name included in the matrix")

    list_parser = commands.add_parser(
        'list', help="list tests below the current directory",
        description="List tests below the current directory supported by any PROGRAM.")
    list_parser.add_argument(
        'programs', nargs='+', metavar='PROGRAM',
        help="program executable name used for test discovery")

    listdir_parser = commands.add_parser(
        'listdir', help="list tests below an explicit root directory",
        description="List tests below ROOT supported by any PROGRAM.")
    listdir_parser.add_argument(
        'root', metavar='ROOT', help="root directory containing tests")
    listdir_parser.add_argument(
        'programs', nargs='+', metavar='PROGRAM',
        help="program executable name used for test discovery")

    results_parser = commands.add_parser(
        'results', help="run tests and print a test-by-program result matrix",
        description="Run tests below the current directory for each program.")
    results_parser.add_argument(
        'programs', nargs='+', metavar='PROGRAM',
        help="program executable to run")
    return parser


# Separate runner arguments from the tested command at the explicit `--` boundary.
def split_program_arguments(arguments):
    try:
        separator = arguments.index('--')
    except ValueError:
        return arguments, []
    return arguments[:separator], arguments[separator + 1:]


# Run one aggregate test command and print its existing summary format.
def run_tests(top_test_dir, data_dir, progs, jobs, test_platform):
    method = get_test_method(progs)
    print("Running tests for '{}':\n".format(method.name), flush=True)
    if os.path.isabs(progs[0]) and not os.path.exists(progs[0]):
        print("Executable '{}' not found!".format(progs[0]))
        return 1

    tester = Tester(top_test_dir, data_dir, method, test_platform)
    try:
        tester.perform_tests(tester.get_test_dirs(), jobs)
    except KeyboardInterrupt:
        print("\nInterrupted.", file=sys.stderr)
        return 130

    if tester.FAILED_TESTS:
        print("FAIL! ({} unexpected failures, {} expected failures, {} tests total)".format(len(tester.FAILED_TESTS), len(tester.XFAILED_TESTS), tester.NUM_TESTS))
        return 1
    print("SUCCESS! ({} unexpected failures, {} expected failures, {} tests total)".format(len(tester.FAILED_TESTS), len(tester.XFAILED_TESTS), tester.NUM_TESTS))
    return 0


# Parse a command, dispatch to the existing test operations, and return its status.
def main(arguments=None):
    if arguments is None:
        arguments = sys.argv[1:]

    parser = build_argument_parser()
    runner_arguments, progs = split_program_arguments(arguments)
    options = parser.parse_args(runner_arguments)
    test_platform = options.platform or ('windows' if progs and uses_wine(progs) else platform.system().lower())
    script_dir = pathlib.Path(__file__).resolve().parent
    data_dir = script_dir / 'data'

    if options.command in ('run', 'test'):
        if not progs:
            parser.error("{} requires `-- PROGRAM [PROGRAM_ARGS...]`".format(options.command))
        top_test_dir = options.root if options.command == 'run' else os.getcwd()
        return run_tests(top_test_dir, data_dir, progs, options.jobs, test_platform)

    if progs:
        parser.error("the `--` program separator is only valid for run and test")
    top_test_dir = options.root if options.command == 'listdir' else os.getcwd()
    if options.command == 'coverage':
        print_test_matrix(test_matrix_from_dict(
            coverage_dict(top_test_dir, data_dir, options.programs, test_platform),
            options.programs))
    elif options.command in ('list', 'listdir'):
        print_existing_tests(test_matrix_from_dict(
            coverage_dict(top_test_dir, data_dir, options.programs, test_platform),
            options.programs))
    else:
        print_test_matrix(test_matrix_from_dict(
            results_dict(top_test_dir, data_dir, options.programs, test_platform),
            options.programs))
    return 0


if __name__ == '__main__':
    try:
        sys.exit(main())
    except ValueError as e:
        error(str(e))
        sys.exit(1)
