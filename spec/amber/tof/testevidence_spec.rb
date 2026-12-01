# frozen_string_literal: true

# {{{ Required files.

require 'amber'

# -------------------------------------------------------------------------- }}}
describe 'command directory' do
  it 'runs in the given directory and leaves the process directory unchanged' do
    pwd = Dir.pwd

    Dir.mktmpdir do |dir|
      stdout, _stderr, status = Amber::TestEvidence.run_from_temp_directory('pwd', dir)

      expect(status).to be_success
      expect(File.realpath(stdout.strip)).to eq(File.realpath(dir))
    end
    expect(Dir.pwd).to eq(pwd)
  end

  it 'leaves the process directory unchanged when the command cannot start' do
    pwd = Dir.pwd

    expect { Amber::TestEvidence.run_from_temp_directory('amber-missing-command-xyz', Dir.tmpdir) }
      .to raise_error(Errno::ENOENT)
    expect(Dir.pwd).to eq(pwd)
  end
end

# {{{ These RSpec tests demonstrate TestEvidence operates correctly.

# rubocop:disable Metrics/BlockLength -- keeps evidence path coverage together
describe 'Test Evidence' do
  describe 'String Functions' do
    it 'does assemble a test output root without browser and language.' do
      options = Amber::CommandLineOptions.parse(ARGV)
      f = Amber::TestEvidence.assemble_test_output_root(options)
      expect(f).to eq("#{Amber::TestEvidence::TEST_OUTPUT_DIR}/")
    end

    it 'does assemble a test output root with browser and language.' do
      ARGV.replace ['--browser', 'Brave', '--language', 'no']
      options = Amber::CommandLineOptions.parse(ARGV)
      f = Amber::TestEvidence.assemble_test_output_root(options)
      expect(f).to eq("#{Amber::TestEvidence::TEST_OUTPUT_DIR}/Brave/no/")
    end

    it 'does not prefix an already absolute test output directory' do
      options = Amber::CommandLineOptions.parse(['--report-dir', 'report'])
      expected = "#{Amber::TestEvidence::TEST_OUTPUT_DIR}/"

      expect(Amber::TestEvidence.assemble_test_output_root(options)).to eq(expected)
    end

    it 'does assemble tex file extension.' do
      ARGV.replace ['--writer', 'LaTeX']
      options = Amber::CommandLineOptions.parse(ARGV)
      f = Amber::TestEvidence.use_file_extension(options)
      expect(f).to eq('.tex')
    end

    it 'does assemble ascii file extension.' do
      ARGV.replace ['--writer', 'Ascii']
      options = Amber::CommandLineOptions.parse(ARGV)
      f = Amber::TestEvidence.use_file_extension(options)
      expect(f).to eq('.txt')
    end
  end

  describe 'step status' do
    it 'replaces an earlier status instead of appending it' do
      options = Amber::Options.new
      options.data[:writer] = 'Ascii'
      filename = 'factory/case/status-replace/status-replace.yaml'
      Amber::TestEvidence.record_test_case_status(filename, 1, 'PASS', options)
      Amber::TestEvidence.record_test_case_status(filename, 1, 'FAIL', options)

      expect(File.read(Amber::TestEvidence.status_path(filename, 1, options))).to eq('FAIL')
    end
  end
end
# rubocop:enable Metrics/BlockLength

# ------------------------------------------------------------------------------
