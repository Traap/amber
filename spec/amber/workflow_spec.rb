# frozen_string_literal: true

require 'amber'
require 'tempfile'

def workflow_case(dir, name, command, requirement: nil)
  path = File.join(dir, name)
  lines = ['case:', '  name: child', '  purpose: child case']
  lines << "  requirement: #{requirement}" if requirement
  lines.concat(['  steps:', "    - command: '#{command}'", '      confirm: ran', '      expectation: done'])
  File.write(path, "#{lines.join("\n")}\n")
  path
end

def write_requirements(dir, body)
  path = File.join(dir, 'factory', 'requirement', 'requirements.yaml')
  FileUtils.mkdir_p(File.dirname(path))
  File.write(path, body)
  path
end

def approved_requirement(identifier, status: 'approved')
  <<~YAML
    extra: ignored
    requirements:
      - identifier: #{identifier}
        title: Sample
        description: A statement.
        kind: user_need
        status: #{status}
        note: ignored
  YAML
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

  it 'stops before the plan is walked when requirements.yaml is missing' do
    Dir.mktmpdir do |dir|
      marker = File.join(dir, 'ran')
      options.data[:report_dir] = dir
      options.data[:dryrun] = false
      options.data[:files] = [workflow_case(dir, 'child.yaml', "touch #{marker}")]

      expect { workflow.orchestrate }.to raise_error(ArgumentError, /requirements\.yaml is missing/)
      expect(File).not_to exist(marker)
    end
  end

  it 'stops before the plan is walked when requirements.yaml is not the document' do
    Dir.mktmpdir do |dir|
      marker = File.join(dir, 'ran')
      options.data[:report_dir] = dir
      options.data[:dryrun] = false
      write_requirements(dir, "extra: true\n")
      options.data[:files] = [workflow_case(dir, 'child.yaml', "touch #{marker}")]

      expect { workflow.orchestrate }.to raise_error(ArgumentError, /is not the requirements document/)
      expect(File).not_to exist(marker)
    end
  end

  it 'walks the plan when a cited token is not in the requirements list' do
    Dir.mktmpdir do |dir|
      marker = File.join(dir, 'ran')
      options.data[:report_dir] = dir
      options.data[:dryrun] = false
      write_requirements(dir, approved_requirement('REQ-1'))
      options.data[:files] = [workflow_case(dir, 'child.yaml', "touch #{marker}", requirement: 'NOT-LISTED')]

      workflow.orchestrate

      expect(File).to exist(marker)
    end
  end

  it 'walks the plan when the cited requirement is retired' do
    Dir.mktmpdir do |dir|
      marker = File.join(dir, 'ran')
      options.data[:report_dir] = dir
      options.data[:dryrun] = false
      write_requirements(dir, approved_requirement('REQ-1', status: 'retired'))
      options.data[:files] = [workflow_case(dir, 'child.yaml', "touch #{marker}", requirement: 'REQ-1')]

      workflow.orchestrate

      expect(File).to exist(marker)
    end
  end
end

describe 'included failures' do
  let(:options) { Amber::Options.new }
  let(:workflow) { Amber::Workflow.new(options) }

  it 'runs a later include after an earlier included case fails' do
    Dir.mktmpdir do |dir|
      marker = File.join(dir, 'ran')
      options.data[:report_dir] = dir
      write_requirements(dir, approved_requirement('REQ-1'))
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
