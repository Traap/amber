# frozen_string_literal: true

RSpec.describe Amber::Execution::CommandAdapter do
  let(:options) { Amber::Options.new }
  let(:run) { Amber::Run.new(options) }
  let(:step) do
    instance_double(
      Amber::TestStep,
      run: run,
      command: 'echo hello',
      workingdir: '/tmp'
    )
  end
  let(:status) { instance_double(Process::Status, success?: true) }

  it 'returns a normalized passed result for a successful command' do
    options.data[:dryrun] = false
    allow(Amber::TestEvidence).to receive(:run_from_temp_directory)
      .with('echo hello', '/tmp')
      .and_return(["hello\n", '', status])

    result = described_class.new.execute(step)

    expect(result).to be_passed
    expect(result.stdout).to eq("hello\n")
    expect(result.metadata[:process_status]).to eq(status)
  end

  it 'returns skipped when the run is a dry run' do
    result = described_class.new.execute(step)

    expect(result).to be_skipped
  end
end
