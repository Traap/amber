# frozen_string_literal: true

# rubocop:disable Metrics/BlockLength -- lifecycle examples stay together
RSpec.describe Amber::TestSuite do
  let(:options) { Amber::Options.new }
  let(:run) { Amber::Run.new(options) }
  let(:suite) do
    described_class.new(
      'factory/suite/web/primitives/primitives.yaml',
      { 'name' => 'primitives', 'purpose' => 'web primitives', 'requirement' => 'REQ-2' },
      run
    )
  end

  it 'takes its name, purpose, and requirement from the suite mapping' do
    expect(suite.type).to eq('Test Suite')
    expect(suite.name).to eq('primitives')
    expect(suite.purpose).to eq('web primitives')
    expect(suite.requirement).to eq('REQ-2')
  end

  it 'prints its name and does not shell out when the run executes' do
    options.data[:dryrun] = false
    options.data[:verbose] = true

    expect(Kernel).not_to receive(:system)
    expect { suite.process }.to output(/Test Suite:\s+primitives/).to_stdout
  end

  it 'records its requirement when logging is on' do
    options.data[:log_requirement] = true

    suite.process

    log = File.join(Amber::TestEvidence::TEST_OUTPUT_DIR, 'requirements.csv')
    expect(File.read(log)).to include("REQ-2 | #{suite.filename}")
  end

  it 'does not record a requirement when logging is off' do
    expect(Amber::TestEvidence).not_to receive(:record_requirement_tested)

    suite.process
  end
end
# rubocop:enable Metrics/BlockLength -- lifecycle examples stay together
