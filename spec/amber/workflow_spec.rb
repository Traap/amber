# frozen_string_literal: true

require 'amber'
require 'tempfile'

def workflow_case(dir, name, command)
  path = File.join(dir, name)
  lines = ['case:', '  name: child', '  purpose: child case', '  steps:',
           "    - command: '#{command}'", '      confirm: ran', '      expectation: done']
  File.write(path, "#{lines.join("\n")}\n")
  path
end

def workflow_plan(dir, first, second)
  path = File.join(dir, 'plan.yaml')
  lines = ['plan:', '  name: parent', '  purpose: parent plan', 'includes:',
           '  - file:', "    - name: #{first}",
           '  - file:', "    - name: #{second}"]
  File.write(path, "#{lines.join("\n")}\n")
  path
end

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

describe 'included failures' do
  let(:options) { Amber::Options.new }
  let(:workflow) { Amber::Workflow.new(options) }

  it 'runs a later include after an earlier included case fails' do
    Dir.mktmpdir do |dir|
      marker = File.join(dir, 'ran')
      failed = workflow_case(dir, 'failed.yaml', 'false')
      later = workflow_case(dir, 'later.yaml', "touch #{marker}")
      options.data[:files] = [workflow_plan(dir, failed, later)]
      options.data[:dryrun] = false

      expect { workflow.orchestrate }
        .to raise_error(Amber::Include::ChildFailure, /failed\.yaml/)
      expect(File).to exist(marker)
    end
  end
end
