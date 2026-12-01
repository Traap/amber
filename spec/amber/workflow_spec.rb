# frozen_string_literal: true

require 'amber'
require 'tempfile'

describe Amber::Workflow do
  let(:options) { Amber::Options.new }
  let(:workflow) { described_class.new(options) }

  it 'rejects empty YAML files' do
    Tempfile.create(['empty', '.yaml']) do |file|
      expect { workflow.parse_yaml_file(file.path) }
        .to raise_error(ArgumentError, /must contain a YAML mapping/)
    end
  end

  it 'closes an injected session pool and does not store one on the options' do
    pool = instance_double(Amber::Execution::WebSessionPool, close: nil)
    options.data[:files] = []
    run = Amber::Run.new(options, web_session_pool: pool)

    described_class.new(options, run: run).orchestrate

    expect(pool).to have_received(:close)
    expect(run.web_session_pool).to be_nil
    expect(Amber::Options.instance_methods(false)).not_to include(:web_session_pool)
  end

  it 'rejects unsupported top-level YAML keys' do
    Tempfile.create(['unsupported', '.yaml']) do |file|
      file.write("unknown:\n  name: invalid\n")
      file.flush

      expect { workflow.parse_yaml_file(file.path) }
        .to raise_error(ArgumentError, /unsupported key: unknown/)
    end
  end
end
