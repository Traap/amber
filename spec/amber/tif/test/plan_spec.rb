# frozen_string_literal: true

# rubocop:disable Metrics/BlockLength -- lifecycle examples stay together
RSpec.describe Amber::TestPlan do
  let(:options) { Amber::Options.new }
  let(:run) { Amber::Run.new(options) }
  let(:plan) do
    described_class.new(
      'factory/plan/master/master.yaml',
      { 'name' => 'master', 'purpose' => 'validate amber', 'requirement' => 'REQ-1' },
      run
    )
  end

  it 'takes its name, purpose, and requirement from the plan mapping' do
    expect(plan.type).to eq('Test Plan')
    expect(plan.name).to eq('master')
    expect(plan.purpose).to eq('validate amber')
    expect(plan.requirement).to eq('REQ-1')
  end

  it 'prints its name and does not shell out when the run executes' do
    options.data[:dryrun] = false
    options.data[:verbose] = true

    expect(Kernel).not_to receive(:system)
    expect { plan.process }.to output(/Test Plan:\s+master/).to_stdout
  end

  it 'records its requirement when logging is on' do
    options.data[:log_requirement] = true

    plan.process

    log = File.join(Amber::TestEvidence::TEST_OUTPUT_DIR, 'requirements.csv')
    expect(File.read(log)).to include("REQ-1 | #{plan.filename}")
  end

  it 'does not record a requirement when logging is off' do
    expect(Amber::TestEvidence).not_to receive(:record_requirement_tested)

    plan.process
  end
end
# rubocop:enable Metrics/BlockLength -- lifecycle examples stay together
