# frozen_string_literal: true

require 'amber'

describe '--list-claims' do
  it 'is off by default' do
    options = Amber::CommandLineOptions.parse([])

    expect(options.list_claims?).to be(false)
  end

  it 'is on when the flag is present' do
    options = Amber::CommandLineOptions.parse(['--list-claims'])

    expect(options.list_claims?).to be(true)
  end

  it 'prints cited claims and does not run the factory' do
    Dir.mktmpdir do |dir|
      marker = File.join(dir, 'ran')
      write_list_claims_factory(dir, marker)
      captured = nil

      expect do
        with_stdout do |io|
          captured = io
          Amber::CLI.new.execute(['--list-claims', '--report-dir', dir, '--nodryrun', '--file', case_path(dir)])
        end
      end.to raise_error(SystemExit) { |error| expect(error.success?).to be(true) }

      expect(captured.string).to include('missing | NO-SUCH | factory/case/demo/demo.yaml')
      expect(captured.string).to include('cited | DI-001 | factory/case/demo/demo.yaml')
      expect(File).not_to exist(marker)
    end
  end
end

def case_path(dir)
  File.join(dir, 'factory/case/demo/demo.yaml')
end

def write_list_claims_factory(dir, marker)
  FileUtils.mkdir_p(File.join(dir, 'factory/requirement'))
  File.write(File.join(dir, 'factory/requirement/requirements.yaml'), <<~YAML)
    requirements:
      - identifier: DI-001
        title: Sample
        description: A statement.
        kind: user_need
        status: approved
  YAML
  FileUtils.mkdir_p(File.join(dir, 'factory/case/demo'))
  File.write(case_path(dir), <<~YAML)
    case:
      name: demo
      purpose: demo
      requirement: DI-001 and NO-SUCH
      steps:
        - command: 'touch #{marker}'
          confirm: ran
          expectation: done
  YAML
end
