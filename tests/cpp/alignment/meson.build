alignment_sample_file_tests = executable(
  'alignment-sample-file-tests',
  'character-property-sample-file-tests.cc',
  build_rpath: build_rpath,
  include_directories: [root_inc, libutil_inc],
  dependencies: [allocator_dep, boost, libxxhash, eigen, math_dep],
  link_with: [libcommon, libmcon, libutil],
)

test('character property sample file snapshots', alignment_sample_file_tests, suite: 'minimal')

ambiguity_tests = executable(
  'ambiguity-tests',
  'ambiguity-tests.cc',
  build_rpath: build_rpath,
  include_directories: [root_inc, libutil_inc],
  dependencies: [allocator_dep, boost, libxxhash, eigen, math_dep],
  link_with: [libcommon, libmcon, libutil],
)

test('observed ambiguity storage', ambiguity_tests, suite: 'minimal')

alignment_dp_tests = executable(
  'alignment-dp-tests',
  'alignment-dp-tests.cc',
  build_rpath: build_rpath,
  include_directories: [root_inc, libutil_inc, native_test_inc],
  dependencies: [allocator_dep, boost, eigen, libdl, math_dep, immer, fmt, cereal],
  link_with: [libbaliphy, libcomputation, libutil],
)

test('alignment dynamic programming', alignment_dp_tests, suite: 'minimal')
