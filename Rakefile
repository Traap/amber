# frozen_string_literal: true

# {{{ Intended Use
#
# You have three basic options as follows:
#   1) rake
#      without options will run RSpec.
#
#   2) rake build:amber
#      builds, runs RSpec, and installs Amber.
#
#   3) rake validate:amber
#      runs Amber's validation plan and assembles a report using docbld.
#
# -------------------------------------------------------------------------- }}}
# {{{ Required files.

require 'open3'
require 'bundler/gem_tasks'
require 'rspec/core/rake_task'
require 'shellwords'

ENV['AMBER_TEST_OUTPUT_DIR'] ||= File.expand_path('report/test-output', __dir__)

# -------------------------------------------------------------------------- }}}
# {{{ Customize Amber build and validate variables.

validate_cmd = lambda {
  [File.join(ENV.fetch('AMBERPATH'), 'bin', 'amber'),
   '--nodryrun', '--log-environment', '--obliterate', '--report-dir=report', '--plan=master']
}
pdf_cmd = -> { ['rake', '--rakefile', File.join(ENV.fetch('DOCBLDPATH'), 'Rakefile'), '--build-all', 'deploy'] }
pwd = ''

# -------------------------------------------------------------------------- }}}
# {{{ Build Amber.

namespace :build do
  desc 'Build and install Amber'
  task :amber do
    sh 'bundle install'
    sh 'bundle exec rake'
    sh 'bundle exec rake install'
    sh 'gem cleanup amber'
  end
end

# -------------------------------------------------------------------------- }}}
# {{{ Validate Amber.

# rubocop:disable Metrics/BlockLength -- keeps validation task grouping readable
namespace :validate do
  # rubocop:enable Metrics/BlockLength -- keeps validation task grouping readable

  desc 'Run CLI and browser validation, then build the report'
  task amber: %i[check_env spec save_wd do_validation verify_report_inputs docbld restore_wd]

  task run:   %i[check_env save_wd do_validation restore_wd]

  task :check_env do
    require_env('AMBERPATH')
    require_env('DOCBLDPATH')
    abort "#{amber_bin} must be executable." unless File.executable?(amber_bin)
  end

  task :save_wd do
    pwd = Dir.getwd
  end

  task :report_dir do
    Dir.chdir File.join(ENV.fetch('AMBERPATH'), 'report')
  end

  task :restore_wd do
    Dir.chdir pwd
  end

  task :do_validation do
    # Exit 3 means an included step failed after the plan finished writing
    # evidence. The validation plan records those results and still builds.
    run_command!(validate_cmd.call, acceptable: [3])
  end

  task :verify_report_inputs do
    report = File.join(ENV.fetch('AMBERPATH'), 'report')
    output = File.join(report, 'test-output')
    results = File.join(output, 'test-results.tex')
    abort "Missing Amber report interface: #{results}" unless File.file?(results)
    abort 'Amber output escaped report/test-output.' if File.directory?(File.join(report, 'home'))

    content = File.read(results)
    required = %w[
      factory/suite/web/primitives/primitives
      factory/case/web/primitives/navigation/navigation
      factory/case/web/primitives/page-mock/page-mock
      factory/case/web/primitives/choices/choices
      factory/case/web/primitives/text-input/text-input
      factory/case/web/primitives/date-range/date-range
      factory/case/web/primitives/date-range-invalid/date-range-invalid
    ]
    missing = required.reject { |path| content.include?(path) }
    abort "Web validation is missing from test-results.tex: #{missing.join(', ')}" unless missing.empty?
  end

  task :docbld do
    Dir.chdir File.join(ENV.fetch('AMBERPATH'), 'report') do
      run_command!(pdf_cmd.call)
    end
  end

  def require_env(name)
    abort "#{name} must be defined." if ENV[name].to_s.empty?
  end

  def amber_bin
    File.join(ENV.fetch('AMBERPATH'), 'bin', 'amber')
  end

  def run_command!(command, acceptable: [])
    puts command.shelljoin
    stdout, stderr, status = Open3.capture3(*command)
    puts stdout unless stdout.empty?
    warn stderr unless stderr.empty?
    return if status.success? || acceptable.include?(status.exitstatus)

    abort "Command failed with status #{status.exitstatus}: #{command.shelljoin}"
  end
end

# -------------------------------------------------------------------------- }}}
# {{{ Run RSpec.

begin
  RSpec::Core::RakeTask.new(:spec)
  task 'spec:browser' do
    sh 'AMBER_BROWSER_SPECS=1 bundle exec rspec spec/amber/execution/browser_integration_spec.rb spec/amber/tif/test/web_case_browser_spec.rb'
  end
  task 'spec:browser:chrome' do
    sh 'AMBER_BROWSER_SPECS=1 AMBER_BROWSER_ONLY=Chrome bundle exec rspec spec/amber/execution/browser_integration_spec.rb spec/amber/tif/test/web_case_browser_spec.rb'
  end
  task default: :spec
rescue StandardError
  puts 'RSpec is not supported on this system.'
  exit
end

# -------------------------------------------------------------------------- }}}
