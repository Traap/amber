# frozen_string_literal: true

RSpec.describe Amber::Execution::Result do
  it 'normalizes output and exposes status predicates' do
    result = described_class.new(
      status: :passed,
      stdout: nil,
      evidence: 'screenshot.png',
      metadata: { browser: 'Chrome' }
    )

    expect(result).to be_passed
    expect(result.stdout).to eq('')
    expect(result.evidence).to eq(['screenshot.png'])
    expect(result.metadata).to eq(browser: 'Chrome')
  end

  it 'rejects unsupported statuses' do
    expect { described_class.new(status: :unknown) }
      .to raise_error(ArgumentError, /Unsupported execution status/)
  end
end

RSpec.describe 'Amber::Execution::Result#status_report' do
  let(:described_class) { Amber::Execution::Result }

  it 'reports a pass from stdout' do
    result = described_class.new(status: :passed, stdout: "ok\n", stderr: 'noise')

    expect(result.status_report).to eq(%W[PASS ok\n])
  end

  it 'reports a failure from stderr, stdout, and the error message' do
    result = described_class.new(
      status: :failed, stdout: 'out', stderr: 'err', error: StandardError.new('boom')
    )

    expect(result.status_report).to eq(%W[FAIL err\nout\nboom])
  end

  it 'reports an exception with empty streams as a failure' do
    result = described_class.new(status: :failed, error: StandardError.new('disk full'))

    expect(result.status_report).to eq(['FAIL', 'disk full'])
  end
end
