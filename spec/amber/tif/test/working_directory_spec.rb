# frozen_string_literal: true

require 'amber'
require 'tmpdir'

def captured_directory(dir, data)
  report = File.join(dir, 'report')
  FileUtils.mkdir_p(File.join(report, 'factory/case/demo'))
  options = Amber::Options.new
  options.data[:dryrun] = false
  options.data[:report_dir] = report
  options.data[:browser] = 'Firefox'
  options.data[:language] = 'English'
  seen = nil
  adapter = Object.new
  adapter.define_singleton_method(:execute) do |step, _context|
    seen = step.workingdir
    Amber::Execution::Result.new(status: :passed)
  end
  registry = Amber::Execution::AdapterRegistry.new(command: adapter)
  run = Amber::Run.new(options, adapter_registry: registry)
  Amber::TestCase.new('factory/case/demo/demo.yaml', data, run).run_command
  seen
end

def demo_case(extra = {})
  { 'name' => 'demo', 'purpose' => 'demo directory' }.merge(extra)
end

def demo_step(extra = {})
  { 'command' => 'pwd', 'confirm' => 'ran', 'expectation' => 'here' }.merge(extra)
end

describe 'command working directory' do
  let(:directory) { File.join(dir, 'report/factory/case/demo') }
  let(:dir) { Dir.mktmpdir('amber-workdir') }

  after { FileUtils.remove_entry(dir) }

  it 'uses the case file directory when the case sets no workingdir' do
    data = demo_case('steps' => [demo_step])

    expect(captured_directory(dir, data)).to eq(directory)
  end

  it 'applies a case workingdir relative to the case file' do
    data = demo_case('workingdir' => 'nested', 'steps' => [demo_step])

    expect(captured_directory(dir, data)).to eq(File.join(directory, 'nested'))
  end

  it 'lets a step workingdir replace the case directory, including the string nil' do
    data = demo_case(
      'workingdir' => 'nested',
      'steps' => [demo_step('workingdir' => 'nil')]
    )

    expect(captured_directory(dir, data)).to eq(File.join(directory, 'nil'))
  end
end
