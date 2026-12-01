# frozen_string_literal: true

require 'amber'

RSpec.describe Amber::Run do
  let(:options) { Amber::Options.new }

  it 'builds a dry run around a fake pool without parsing ARGV' do
    pool = Object.new
    run = described_class.new(options, web_session_pool: pool)

    expect(run.web_session_pool).to equal(pool)
    expect(run.mode).to eq(:dry_run)
    expect(run.options).to equal(options)
  end

  it 'echoes when simulate is set, including over nodryrun' do
    options.data[:dryrun] = false
    options.data[:simulate] = true
    expect(described_class.new(options).mode).to eq(:simulate)
  end

  it 'executes when nodryrun is set and simulate is not' do
    options.data[:dryrun] = false
    expect(described_class.new(options).mode).to eq(:execute)
  end

  it 'rejects a service the run does not own' do
    expect { described_class.new(options, writer: 'LaTeX') }
      .to raise_error(ArgumentError, /Unknown run service: writer/)
  end
end
