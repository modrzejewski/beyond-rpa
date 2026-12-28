project(
  'beyond-rpa',
  'fortran',
  version : '1.0.0',
  default_options : [
    'warning_level=3',
    'buildtype=plain',
    'backend=ninja',
  ]
)

if meson.backend() != 'ninja'
  error('This project only supports the Ninja backend.')
endif

subdir('src')

# Compiler command string constructed solely for launcher metadata
# logging in bin/run
fc = meson.get_compiler('fortran')
compiler_cmd = fc.cmd_array()[0]
foreach arg : get_option('fortran_args')
  compiler_cmd += ' ' + arg
endforeach

# Linker flags (including MKL, BLAS, and LAPACK dependencies) are configured
# per profile in .meson/profiles/*.ini
a_exe = executable('a', sources)

python = import('python').find_installation('python3')
post_build = files('.meson/scripts/post_build.py')
bin_dir = meson.project_source_root() / 'bin'

launcher_cmd = meson.get_external_property('launcher', '')
intel_caf_config = meson.get_external_property('intel_coarray_config', '')

post_build_target = custom_target('post_build_tasks',
  input : a_exe,
  output : 'post_build.done',
  command : [
    python, post_build, '@INPUT@', bin_dir,
    launcher_cmd, intel_caf_config, compiler_cmd,
    '@OUTPUT@',
  ],
  depend_files : files('src/LauncherScript.py'),
  build_by_default : true,
)

pytest = find_program('pytest', required: false)

if pytest.found()
  test('basis',
    pytest,
    args: [
      '-v', '-s',
      '--junitxml=basis_report.xml',
      meson.project_source_root() / 'tests' / 'basis' / 'test_basis.py'
    ],
    depends: post_build_target,
    timeout: 600,
    workdir: meson.project_source_root()
  )

  test('cc_repo',
    pytest,
    args: [
      '-v', '-s',
      '--junitxml=cc_repo_report.xml',
      meson.project_source_root() / 'tests' / 'basis' / 'test_cc_repo.py'
    ],
    depends: post_build_target,
    timeout: 120,
    workdir: meson.project_source_root()
  )

  test('rpa+ph',
    pytest,
    args: [
      '-v', '-s',
      '--junitxml=ph_report.xml',
      meson.project_source_root() / 'tests' / 'rpa' / 'test_ph.py'
    ],
    depends: post_build_target,
    timeout: 600,
    workdir: meson.project_source_root()
  )

  test('rpt2',
    pytest,
    args: [
      '-v', '-s',
      '--junitxml=rpt2_report.xml',
      meson.project_source_root() / 'tests' / 'rpa' / 'test_rpt2.py'
    ],
    depends: post_build_target,
    timeout: 900,
    workdir: meson.project_source_root()
  )

  test('frozen_core',
    pytest,
    args: [
      '-v', '-s',
      '--junitxml=frozen_core_report.xml',
      meson.project_source_root() / 'tests' / 'rpa' / 'test_frozen_core.py'
    ],
    depends: post_build_target,
    timeout: 1800,
    workdir: meson.project_source_root()
  )

  test('ecp',
    pytest,
    args: [
      '-v', '-s',
      '--junitxml=ecp_report.xml',
      meson.project_source_root() / 'tests' / 'ecp' / 'test_ecp.py'
    ],
    depends: post_build_target,
    timeout: 1800,
    workdir: meson.project_source_root()
  )

  test('ecp_atomization',
    pytest,
    args: [
      '-v', '-s',
      '--junitxml=ecp_atomization_report.xml',
      meson.project_source_root() / 'tests' / 'ecp' / 'test_atomization.py'
    ],
    depends: post_build_target,
    timeout: 1800,
    workdir: meson.project_source_root()
  )

  test('embedding',
    pytest,
    args: [
      '-v', '-s',
      '--junitxml=embedding_report.xml',
      meson.project_source_root() / 'tests' / 'embedding' / 'test_point_charges.py'
    ],
    depends: post_build_target,
    timeout: 1800,
    workdir: meson.project_source_root()
  )

  test('quadrupole',
    pytest,
    args: [
      '-v', '-s',
      '--junitxml=quadrupole_report.xml',
      meson.project_source_root() / 'tests' / 'integrals' / 'test_quadrupole.py'
    ],
    depends: post_build_target,
    timeout: 600,
    workdir: meson.project_source_root()
  )

  test('semicore_thc',
    pytest,
    args: [
      '-v', '-s',
      '--junitxml=semicore_thc_report.xml',
      meson.project_source_root() / 'tests' / 'integrals' / 'test_semicore_thc.py'
    ],
    depends: post_build_target,
    timeout: 1200,
    workdir: meson.project_source_root()
  )

  test('local_thc_pruning',
    pytest,
    args: [
      '-v', '-s',
      '--junitxml=local_thc_pruning_report.xml',
      meson.project_source_root() / 'tests' / 'integrals' / 'test_local_thc_pruning.py'
    ],
    depends: post_build_target,
    timeout: 900,
    workdir: meson.project_source_root()
  )
else
  message('pytest not found. Install pytest in your environment or run scripts in tests/ manually.')
endif
