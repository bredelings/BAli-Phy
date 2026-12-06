project('bali-phy', ['cpp','c'],
        version: '4.4.0-dev',
        default_options : [
          'cpp_std=c++23',
          'warning_level=3',
          'buildtype=release',
          'b_ndebug=if-release'
        ],
        meson_version: '>= 1.6',
        license: 'GPLv2')

cpp = meson.get_compiler('cpp')
cc = meson.get_compiler('c')
python = import('python').find_installation()
fs = import('fs')

# Custom Boost installations may use @rpath library names without an automatic build-tree rpath.
# Meson removes this extra search path on installation, preserving the packaged library paths.
build_rpath = get_option('build-rpath')

windows_test_wrapper = []
if host_machine.system() == 'windows' and meson.is_cross_build()
  wine64 = find_program('/usr/lib/wine/wine64', 'wine64', 'wine', native: true)
  windows_test_wrapper = [wine64]
endif

# 2. Write a 'config.h'
conf_data = configuration_data()
conf_data.set('DEBUG_DEPENDENT_REPLAY', get_option('debug-dependent-replay'))

# 2.1. Write some info to 'config.h'
conf_data.set_quoted('PACKAGE_VERSION', meson.project_version())
conf_data.set_quoted('_ARCH_', host_machine.system()+' ' + host_machine.cpu_family())
conf_data.set_quoted('_COMPILER_', cpp.get_id() + ' ' + cpp.version() + ' ' + host_machine.cpu_family())

# 2.2. Write header and function checks to'config.h'
conf_data.set('HAVE_SYS_RESOURCE_H', cpp.has_header('sys/resource.h'))
conf_data.set('HAVE_LOG_2', cpp.has_function('log2'))
conf_data.set('HAVE_FEENABLEEXCEPT', cpp.compiles(
  '#include <fenv.h>\nint main() { feenableexcept(FE_INVALID); return 0; }',
  name: 'feenableexcept'
))

# 2.3. Write config file, get root_inc to include it, and tell the compiler it exists.
configure_file(output : 'config.h', configuration : conf_data)
root_inc = include_directories('.','src')
add_project_arguments('-DHAVE_CONFIG_H', language : 'cpp')
add_global_arguments('-DXXH_NO_INLINE_HINTS=1', language: 'c')


# 3. Set compiler flags

# 3.1 Set warning flags
warn_flags = ['-Wno-sign-compare','-Wno-maybe-uninitialized','-Woverloaded-virtual','-Wstrict-aliasing','-Wno-unknown-pragmas', '-fdiagnostics-show-template-tree']

add_project_arguments(cpp.get_supported_arguments(warn_flags), language : 'cpp')

# 3.2 Set optimization flags

opt_flags=[]
insn_set='baseline'
if get_option('cpu-arch') != 'baseline'
  insn_flags = ['-march=' + get_option('cpu-arch')]
  supp_insn_flags = cpp.get_supported_arguments(insn_flags)
  if supp_insn_flags != []
    insn_set=get_option('cpu-arch')
    add_project_arguments(supp_insn_flags, language : 'cpp')
  endif
endif

if get_option('optimization') == '2' or get_option('optimization') == '3'
  opt_flags = opt_flags + ['-funroll-loops','-fno-math-errno','-fno-signed-zeros']
  add_project_arguments(cpp.get_supported_arguments(opt_flags), language : 'cpp')
endif


# 3.3 Enable/Disable extra debugging for dynamic programming
assertions_off = get_option('b_ndebug') == 'true' or (get_option('b_ndebug') == 'if-release' and
                                                      (get_option('buildtype') == 'release' or
                                                       get_option('buildtype') == 'plain')
                                                     )
if assertions_off
  add_project_arguments('-DNDEBUG_DP', language : 'cpp')
endif

# 4. Dependencies

# Select for the host, including Windows cross-builds on Linux. AddressSanitizer
# must retain its own allocation interception instead of linking jemalloc.
allocator_request = get_option('allocator')
allocator_used = 'system'
allocator_dep = declare_dependency()
allocator_supported = host_machine.system() in ['linux', 'darwin']
address_sanitizer = get_option('b_sanitize').contains('address')
if allocator_request == 'jemalloc' and (not allocator_supported or address_sanitizer)
  error('jemalloc requires Linux/macOS without AddressSanitizer; use -Dallocator=system')
endif
if allocator_request != 'system' and allocator_supported and not address_sanitizer
  jemalloc_dep = dependency('jemalloc', method: 'pkg-config', static: false,
                           required: allocator_request == 'jemalloc', allow_fallback: false)
  if jemalloc_dep.found()
    # Compiler drivers may enable --as-needed even when Meson's b_asneeded is false.
    # Retain jemalloc for targets without direct allocation calls as well.
    if host_machine.system() == 'linux'
      jemalloc_library = jemalloc_dep.get_variable(pkgconfig: 'libdir') / 'libjemalloc.so'
      # Keep this sequence in one argument so Meson cannot deduplicate or reorder the
      # library away from its flags. Restore the linker state before other dependencies.
      allocator_keep = ['-Wl,--push-state,--no-as-needed,' + jemalloc_library + ',--pop-state']
    else
      jemalloc_library = jemalloc_dep.get_variable(pkgconfig: 'libdir') / 'libjemalloc.dylib'
      allocator_keep = ['-Wl,-needed_library,' + jemalloc_library]
    endif
    allocator_dep = declare_dependency(dependencies: jemalloc_dep, link_args: allocator_keep)
    allocator_used = 'jemalloc ' + jemalloc_dep.version()
  else
    warning('jemalloc was not found; using the system allocator. ' +
            'Install jemalloc development files or select -Dallocator=system.')
  endif
elif allocator_request == 'auto' and address_sanitizer
  message('AddressSanitizer enabled: using the system allocator')
endif


threads = dependency('threads')

if host_machine.system() == 'darwin'
  add_project_arguments('-fvisibility=default', language : 'cpp')
endif

cairo = dependency('cairo', required: false)
if not cairo.found()
  used_cairo = 'not found'
  cairo = disabler()
else
  used_cairo = 'system'
endif

if get_option('with-mpi')
  mpi = dependency('mpi', language='cpp')
endif

boost_modules = ['random', 'chrono', 'json']
if get_option('with-mpi')
  boost_modules += ['serialization', 'mpi']
endif

# NOTE: we can't use cpp_debug_stl unless we build our own BOOST.
# But we don't have to build it inside of bali-phy.

boost = dependency('boost', version: '>=1.81.0', modules : boost_modules).as_system()

cli11 = dependency('CLI11', version: '>=2.6.1').as_system()

## Handle auto / system / internal method of finding/building EIGEN
eigen = dependency('eigen3').as_system()

fmt = dependency('fmt', static: true).as_system()

libxxhash = dependency('libxxhash', static: true, fallback: ['xxhash', 'xxhash_dep']).as_system()

# Build the wrapped Zstd statically by default, while allowing normal library
# discovery for an installed Zstd.
libzstd = dependency('libzstd',
                     fallback: ['zstd', 'libzstd_dep'],
                     default_options: ['default_library=static',
                                       'bin_programs=false',
                                       'legacy_level=0',
                                       'multi_thread=disabled',
                                       'zlib=disabled',
                                       'lzma=disabled',
                                       'lz4=disabled']).as_system()

# utf8proc provides the Unicode category and case-conversion data used by the
# Unicode helpers.  Keep the WrapDB fallback static so build-tree tests do not
# depend on the install prefix being present in LD_LIBRARY_PATH.
utf8proc_dep = dependency('libutf8proc',
                          fallback: ['utf8proc', 'utf8proc_dep'],
                          default_options: ['default_library=static',
                                            'tests=disabled']).as_system()
if utf8proc_dep.type_name() == 'internal'
  # The static WrapDB fallback needs this on Windows so utf8proc.h does not
  # declare dllimport symbols while we link libutf8proc.a.
  utf8proc_dep = declare_dependency(dependencies: utf8proc_dep,
                                    compile_args: ['-DUTF8PROC_STATIC'])
endif

if host_machine.system() == 'windows'
  # We should have a system of 'cygwin' for cygwin.
  subdir('external/dlfcn-win32')
else
  libdl = cpp.find_library('dl')
endif

cereal = dependency('cereal').as_system()

subdir('external/immer/')

# The checked-in scanner uses the bundled RE-flex runtime.
subdir('external/re-flex')

math_dep = cpp.find_library('m', required:false)

small_fasta = fs.relative_to(files('examples/5S-rRNA/5d-muscle.fasta')[0], meson.project_build_root())
big_fasta = fs.relative_to(files('examples/5S-rRNA/48-muscle.fasta')[0], meson.project_build_root())
builtins = meson.project_build_root()/'src/builtins'
# Match BAli-Phy's host path-list syntax; a colon would split Windows drive letters.
package_path_separator = host_machine.system() == 'windows' ? ';' : ':'
packagepath = '--package-path=@0@@1@@2@'.format(
  builtins, package_path_separator, meson.project_source_root())

randomseed = get_option('test_seed')
if randomseed == ''
  seed_result = run_command(python, '-c', 'import random; print(random.randint(0, 2**32-1))', check: true)
  randomseed = seed_result.stdout().strip()
endif
message('Test seed: ' + randomseed)

subdir('src')

subdir('tests/cpp')

subdir('doc')

# Run internal tests
run_tests = meson.project_source_root()/'tests/run-tests.py'
test_platform = '--platform=' + host_machine.system()
test_dir = meson.project_source_root()/'tests'

# Check runtime results and rejected programs that successful analysis runs do not verify.
# Keep this selection small enough for slow and instrumented builds.
minimal_internal_tests = [
  'haskell/MCMC/DependentReplay',
  'haskell/MCMC/BoxedLogProbabilityDependencies',
  'haskell/MCMC/ZeroProposalRatio',
  'haskell/Foreign/ImportBoundary',
  'haskell/Data/Array/Runtime',
  'haskell/Data/Vector/Runtime',
  'haskell/Probability/ProbabilityParameterTails',
  'haskell/Exceptions/RepeatedCatch',
  'haskell/PatternFailures/1',
  'haskell/Layout/DestructiveCloseRecovery',
  'haskell/Coerce/NominalFamily',
  'parse/error/1',
]

test_list = run_command(python, run_tests, test_platform, 'listdir', test_dir, baliphy.full_path(),
                        check: true).stdout().split()
foreach test: test_list
  # Keep the small probabilistic-program selection available on slow and instrumented builds.
  minimal = test.startswith('prob_prog/demos/') or test == 'prob_prog/coal_mining' or test.startswith('prob_prog/cluster/')
  minimal = minimal or test in minimal_internal_tests
  test('bali-phy testsuite ' + test,
       python,
       suite: minimal ? ['minimal'] : [],
       timeout: 300,
       workdir: test_dir,
       args:[run_tests, test_platform, 'run', test, '--',
             windows_test_wrapper, baliphy.full_path(), packagepath, '--seed', randomseed])
endforeach

# Install non-executable files

if host_machine.system() == 'windows'
  install_data('scripts/bpy-summarize', rename: 'bpy-summarize.py', install_dir: 'bin')
  install_data('scripts/bpy-summarize.cmd', install_dir: 'bin')
  install_data('scripts/bpy-summarize.sh', rename: 'bpy-summarize',
               install_mode: 'rwxr-xr-x', install_dir: 'bin')
else
  install_data('scripts/bpy-summarize', install_mode: 'rwxr-xr-x', install_dir: 'bin')
endif
install_data([
    'scripts/bpy-summarize-assets/highlight.min.js',
    'scripts/bpy-summarize-assets/table-sort.js',
    'scripts/bpy-summarize-assets/positive-selection.js',
    'scripts/bpy-summarize-assets/haskell.min.js',
    'scripts/bpy-summarize-assets/atom-one-light.min.css',
    'scripts/bpy-summarize-assets/LICENSE',
  ],
  install_dir: 'lib/bali-phy/libexec/bpy-summarize-assets',
)
install_data([
    'scripts/bpy-summarize-assets/x3dom-1.8.3/x3dom.js',
    'scripts/bpy-summarize-assets/x3dom-1.8.3/x3dom.css',
    'scripts/bpy-summarize-assets/x3dom-1.8.3/LICENSE.md',
    'scripts/bpy-summarize-assets/x3dom-1.8.3/README.md',
  ],
  install_dir: 'lib/bali-phy/libexec/bpy-summarize-assets/x3dom-1.8.3',
)
if host_machine.system() == 'windows'
  install_data('scripts/bali-phy-pkg.py', install_dir: 'bin')
  install_data('scripts/bali-phy-pkg.cmd', install_dir: 'bin')
  install_data('scripts/bali-phy-pkg.sh', rename: 'bali-phy-pkg',
               install_mode: 'rwxr-xr-x', install_dir: 'bin')
else
  install_data('scripts/bali-phy-pkg.py', rename: 'bali-phy-pkg', install_mode: 'rwxr-xr-x', install_dir: 'bin')
endif
install_data(['scripts/compare-runs.R', 'scripts/compare-runs2.R',
              'scripts/plot-SRQ.R', 'scripts/plot-support-levels.R',
              'scripts/tree-plot.R', 'scripts/tree-plot-3D.R'],
             install_dir:'lib/bali-phy/libexec')

install_subdir('haskell', install_dir: 'lib/bali-phy')
install_subdir('bindings', install_dir: 'lib/bali-phy')
install_subdir('help', install_dir: 'lib/bali-phy')
install_subdir('examples', install_dir: get_option('datadir')/'doc/bali-phy')

test('bpy-summarize character properties',
     python,
     suite: 'minimal',
     args: [files('tests/scripts/test_bpy_summarize_properties.py')])

test('bpy-summarize scalar report',
     python,
     suite: 'minimal',
     args: [files('tests/scripts/test_bpy_summarize_scalars.py')])

test('bali-phy-pkg',
     python,
     suite: 'minimal',
     args: [files('tests/scripts/test_bali_phy_pkg.py')])

if host_machine.system() == 'windows'
  windows_runtime_dll_args = [
    files('scripts/install-windows-runtime-dlls.py'),
    '--bindir', get_option('bindir'),
  ]

  if meson.is_cross_build()
    boost_root = meson.get_external_property('boost_root', '')
    if boost_root != ''
      windows_runtime_dll_args += ['--boost-root', boost_root]
    endif

    mingw_prefix = meson.get_external_property('mingw_prefix', '')
    if mingw_prefix != ''
      windows_objdump = find_program(
        'x86_64-w64-mingw32ucrt-objdump', 'x86_64-w64-mingw32-objdump', 'objdump', native: true
      )
      windows_runtime_dll_args += [
        '--mingw-prefix', mingw_prefix,
        '--objdump', windows_objdump.full_path(),
      ]
    endif
  endif

  meson.add_install_script(python, windows_runtime_dll_args + ['--cxx'] + cpp.cmd_array())
endif

# Print a summary of the configuration

summary({'arch': host_machine.cpu_family(),
         'instruction set': insn_set,
         'host': host_machine.system(),
        }, section: 'Architecture')

summary({'prefix': get_option('prefix'),
        },section: 'Directories')

assertions_enabled = 'enabled'
if assertions_off
  assertions_enabled = 'disabled'
endif

summary({'optimization': get_option('optimization'),
         'debug': get_option('debug'),
         'assertions': assertions_enabled,
        },section: 'Configuration')

summary({
         'allocator': allocator_used,
         'cairo': used_cairo,
         'RE/flex': 'bundled 6.3.0 (portable runtime)'
        },section: 'Libraries')
