# frozen_string_literal: true

require 'amber'

RSpec.describe 'step writers record Execution::Result' do
  let(:options) { Amber::Options.new }

  before { options.data[:dryrun] = false }

  %w[Ascii LaTeX].each do |writer|
    it "writes PASS, the step log, and the status file for a #{writer} command" do
      prove_command(options, writer, 'pass', 'echo amber-pass', 'PASS', 'amber-pass')
    end

    it "records a #{writer} adapter exception as FAIL" do
      allow(Amber::TestEvidence).to receive(:run_from_temp_directory).and_raise(StandardError, 'disk full')
      prove_command(options, writer, 'fail', 'missing', 'FAIL', 'disk full')
    end
  end

  it 'hands the writer a Result for a command step and a web step' do
    options.data[:writer] = 'Ascii'
    command = build_step(options, 'factory/case/result-command/result-command.yaml', 'command' => 'echo same')
    web = build_step(options, 'factory/case/result-web/result-web.yaml',
                     'type' => 'web', 'action' => 'navigate', 'target' => 'fixture://home')

    expect(command.decoratee.run_command).to be_a(Amber::Execution::Result)
    expect(web.decoratee.run_command).to be_a(Amber::Execution::Result)
  end
end

# rubocop:disable Metrics/AbcSize -- asserts the step log and the status file together
def prove_command(options, writer, name, command, word, text)
  options.data[:writer] = writer
  filename = "factory/case/result-#{name}-#{writer}/result-#{name}-#{writer}.yaml"
  step = command_step(options, filename, command)

  expect { step.process }.not_to raise_error
  expect(File.read(evidence_file(options, filename, '-step-001-status'))).to eq(word)
  expect(File.read(log_file(options, filename))).to include(word).and include(text)
end
# rubocop:enable Metrics/AbcSize

def command_step(options, filename, command)
  Amber::WriterFactory.get_test_step(
    filename, { 'name' => 'step' }, Amber::Run.new(options),
    { 'command' => command, 'confirm' => 'ran', 'expectation' => 'ok' }, 1, nil
  )
end

def build_step(options, filename, step)
  registry = Amber::Execution::AdapterRegistry.new(
    web: Amber::Execution::WebAdapter.new(
      navigate: proc { Amber::Execution::Result.new(status: :passed, stdout: 'opened') }
    )
  )
  Amber::WriterFactory.get_test_step(
    filename, { 'name' => 'step' }, Amber::Run.new(options, adapter_registry: registry), step, 1, nil
  )
end

def log_file(options, filename)
  suffix = options.writer == 'LaTeX' ? '-step-001-log' : ''
  evidence_file(options, filename, suffix)
end

def evidence_file(options, filename, suffix)
  root = Amber::TestEvidence.assemble_test_output_root(options)
  ext = Amber::TestEvidence.use_file_extension(options)
  File.join(root, File.dirname(filename), "#{File.basename(filename, '.*')}#{suffix}#{ext}")
end
