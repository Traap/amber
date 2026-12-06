# frozen_string_literal: true

require 'amber'

def requirement_yaml(identifier:, status: 'approved', kind: 'user_need', title: 'Sample', description: 'A statement.')
  <<~YAML
    extra: ignored
    requirements:
      - identifier: #{identifier.inspect}
        title: #{title.inspect}
        description: #{description.inspect}
        kind: #{kind.inspect}
        status: #{status.inspect}
        note: ignored
  YAML
end

def with_requirement_file(body)
  Dir.mktmpdir do |dir|
    path = File.join(dir, 'requirements.yaml')
    File.write(path, body)
    yield path
  end
end

describe Amber::RequirementList do
  let(:report_dir) { File.expand_path('../../../report', __dir__) }

  it 'loads the report factory and keeps the six intended-use requirements' do
    list = described_class.load(File.join(report_dir, 'factory/requirement/requirements.yaml'))

    expect(list.identifiers).to eq(%w[AMBER-IUR-001 AMBER-IUR-002 AMBER-IUR-003 AMBER-IUR-004 AMBER-IUR-005 AMBER-IUR-006])
  end

  it 'ignores unknown keys and accepts draft and design_input' do
    with_requirement_file(requirement_yaml(identifier: 'DI-001', status: 'draft', kind: 'design_input')) do |path|
      list = described_class.load(path)

      expect(list.entries.first).to eq(
        identifier: 'DI-001', title: 'Sample', description: 'A statement.',
        kind: 'design_input', status: 'draft'
      )
    end
  end

  it 'names a missing file' do
    Dir.mktmpdir do |dir|
      path = File.join(dir, 'requirements.yaml')

      expect { described_class.load(path) }.to raise_error(ArgumentError, /requirements\.yaml is missing/)
    end
  end

  it 'names an unreadable path' do
    Dir.mktmpdir do |dir|
      expect { described_class.load(dir) }.to raise_error(ArgumentError, /is unreadable/)
    end
  end

  it 'rejects a file that is not the document' do
    with_requirement_file("requirements: [\n") do |path|
      expect { described_class.load(path) }
        .to raise_error(ArgumentError, /is not the requirements document/)
    end
  end

  {
    "[]\n" => /must be a YAML mapping/,
    "extra: true\n" => /requirements must be a list/,
    "requirements:\n  - DI-001\n" => /each requirement must be a mapping/,
    "requirements:\n  - identifier: DI-001\n    description: A statement.\n    kind: user_need\n    status: approved\n" => /missing key: title/,
    "requirements:\n  - identifier: DI-001\n    title: '   '\n    description: A statement.\n    kind: user_need\n    status: approved\n" => /title must be a non-empty string/
  }.each do |body, message|
    it "rejects #{message.source}" do
      with_requirement_file(body) do |path|
        expect { described_class.load(path) }.to raise_error(ArgumentError, message)
      end
    end
  end

  it 'rejects a kind outside the two names' do
    with_requirement_file(requirement_yaml(identifier: 'DI-001', kind: 'need')) do |path|
      expect { described_class.load(path) }
        .to raise_error(ArgumentError, /kind must be user_need or design_input/)
    end
  end

  it 'rejects a status outside the three names' do
    with_requirement_file(requirement_yaml(identifier: 'DI-001', status: 'open')) do |path|
      expect { described_class.load(path) }
        .to raise_error(ArgumentError, /status must be draft, approved, or retired/)
    end
  end

  it 'rejects a repeated identifier' do
    body = <<~YAML
      requirements:
        - identifier: DI-001
          title: One
          description: First
          kind: user_need
          status: approved
        - identifier: DI-001
          title: Two
          description: Second
          kind: user_need
          status: approved
    YAML
    with_requirement_file(body) do |path|
      expect { described_class.load(path) }.to raise_error(ArgumentError, /identifier DI-001 is repeated/)
    end
  end

  ['1 and 2', 'A B', 'A,B', '[A]', 'A;B', 'A->B', 'DI-and-001'].each do |identifier|
    it "rejects identifier #{identifier}" do
      with_requirement_file(requirement_yaml(identifier: identifier)) do |path|
        expect { described_class.load(path) }
          .to raise_error(ArgumentError, /is not a stable token/)
      end
    end
  end

  it 'lists a missing citation before the cited tokens' do
    Dir.mktmpdir do |dir|
      write_factory_case(dir, 'DI-001 and NO-SUCH')
      options = Amber::Options.new
      options.data[:report_dir] = dir

      expect(described_class.report(options)).to eq(<<~REPORT)
        missing | NO-SUCH | factory/case/demo/demo.yaml

        cited | DI-001 | factory/case/demo/demo.yaml
        cited | NO-SUCH | factory/case/demo/demo.yaml
      REPORT
    end
  end

  it 'reports no missing citation in the report factory' do
    options = Amber::Options.new
    options.data[:report_dir] = report_dir

    expect(described_class.report(options)).to start_with("missing | (none)\n")
    expect(described_class.report(options)).to include('cited | AMBER-IUR-001 |')
  end

  it 'stops the list when a factory file is not valid YAML' do
    Dir.mktmpdir do |dir|
      FileUtils.mkdir_p(File.join(dir, 'factory/requirement'))
      File.write(File.join(dir, 'factory/requirement/requirements.yaml'), requirement_yaml(identifier: 'DI-001'))
      FileUtils.mkdir_p(File.join(dir, 'factory/case/bad'))
      File.write(File.join(dir, 'factory/case/bad/bad.yaml'), "case: [\n")
      options = Amber::Options.new
      options.data[:report_dir] = dir

      expect { described_class.report(options) }.to raise_error(ArgumentError, /bad\.yaml is unreadable/)
    end
  end
end

def write_factory_case(dir, requirement)
  FileUtils.mkdir_p(File.join(dir, 'factory/requirement'))
  File.write(File.join(dir, 'factory/requirement/requirements.yaml'), requirement_yaml(identifier: 'DI-001'))
  FileUtils.mkdir_p(File.join(dir, 'factory/case/demo'))
  File.write(File.join(dir, 'factory/case/demo/demo.yaml'), <<~YAML)
    case:
      name: demo
      purpose: demo
      requirement: #{requirement}
  YAML
end
