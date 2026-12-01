# frozen_string_literal: true

require 'amber'
require 'tmpdir'

def include_run(data, options = Amber::Options.new)
  options.data[:dryrun] = false
  Amber::Include.new(data, Amber::Run.new(options))
end

describe 'Include paths' do
  it 'walks a nested case path on the parent run' do
    options = Amber::Options.new
    include_file = include_run({ 'folder' => 'cli/options', 'case' => [{ 'name' => 'browser' }] }, options)
    workflow = instance_double(Amber::Workflow, walk: nil)
    allow(Amber::Workflow).to receive(:new).with(options, run: include_file.run).and_return(workflow)

    include_file.run_command

    expect(workflow).to have_received(:walk)
      .with(['factory/case/cli/options/browser/browser.yaml'])
  end

  it 'walks several suite names' do
    options = Amber::Options.new
    data = { 'suite' => [{ 'name' => 'browser' }, { 'name' => 'case' }] }
    include_file = include_run(data, options)
    workflow = instance_double(Amber::Workflow, walk: nil)
    allow(Amber::Workflow).to receive(:new).with(options, run: include_file.run).and_return(workflow)

    include_file.run_command

    expect(workflow).to have_received(:walk).with(
      ['factory/suite/browser/browser.yaml', 'factory/suite/case/case.yaml']
    )
  end
end

def write_case(dir, command, name = 'child.yaml')
  path = File.join(dir, name)
  lines = ['case:', '  name: child', '  purpose: child case', '  steps:',
           "    - command: '#{command}'", '      confirm: ran', '      expectation: done']
  File.write(path, "#{lines.join("\n")}\n")
  path
end

describe 'Include execution' do
  let(:options) { Amber::Options.new }

  it 'fails the include when the included case fails' do
    Dir.mktmpdir do |dir|
      path = write_case(dir, 'false')

      expect { include_run({ 'file' => [{ 'name' => path }] }, options).run_command }
        .to raise_error(Amber::Include::ChildFailure, /#{Regexp.escape(path)}/)
    end
  end

  it 'records the factory path and leaves the parent browser pool open' do
    pool = instance_double(Amber::Execution::WebSessionPool, close: nil)
    options.data[:log_command] = true
    options.data[:dryrun] = false
    run = Amber::Run.new(options, web_session_pool: pool)

    Dir.mktmpdir do |dir|
      path = write_case(dir, 'true')

      expect(Kernel).not_to receive(:system)
      Amber::Include.new({ 'file' => [{ 'name' => path }] }, run).run_command

      log = File.join(Amber::TestEvidence.test_output_directory(options), 'commands.log')
      expect(File.read(log)).to include(path)
      expect(File.read(log)).not_to include('bin/amber')
      expect(pool).not_to have_received(:close)
    end
  end
end

describe 'Include failure order' do
  let(:options) { Amber::Options.new }

  it 'runs a later included file before reporting the failure' do
    Dir.mktmpdir do |dir|
      failed = write_case(dir, 'false', 'failed.yaml')
      marker = File.join(dir, 'ran')
      later = write_case(dir, "touch #{marker}", 'later.yaml')
      data = { 'file' => [{ 'name' => failed }, { 'name' => later }] }

      expect { include_run(data, options).run_command }
        .to raise_error(Amber::Include::ChildFailure, /#{Regexp.escape(failed)}/)
      expect(File).to exist(marker)
    end
  end
end
