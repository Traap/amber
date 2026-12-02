# frozen_string_literal: true

require 'fileutils'
require 'stringio'
require 'tmpdir'

require 'simplecov'
SimpleCov.start do
  enable_coverage :line
  command_name 'Unit Tests'
  add_filter '/spec/'
  add_group 'Library', 'lib/'
  track_files 'lib/**/*.rb'
  # Unit suite measured 88.24% (1470 / 1666). Keep rake red below that line rate.
  minimum_coverage line: 88
end

rspec_output_dir = ENV['AMBER_TEST_OUTPUT_DIR']
unless rspec_output_dir
  rspec_output_dir = Dir.mktmpdir('amber-rspec-test-output')
  ENV['AMBER_TEST_OUTPUT_DIR'] = rspec_output_dir
  at_exit { FileUtils.remove_entry(rspec_output_dir) }
end

require 'amber'

module AmberSpecSupport
  def with_stdout
    original = $stdout
    captured = StringIO.new
    $stdout = captured
    yield captured
    captured.string
  ensure
    $stdout = original
  end
end

RSpec.configure do |config|
  config.include AmberSpecSupport
  config.filter_run_excluding(browser: true) unless ENV['AMBER_BROWSER_SPECS'] == '1'

  config.expect_with :rspec do |expectations|
    expectations.include_chain_clauses_in_custom_matcher_descriptions = true
  end

  config.mock_with :rspec do |mocks|
    mocks.verify_partial_doubles = true
  end

  config.shared_context_metadata_behavior = :apply_to_host_groups
end
