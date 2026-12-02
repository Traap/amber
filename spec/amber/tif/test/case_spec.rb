# frozen_string_literal: true

# rubocop:disable Metrics/BlockLength -- lifecycle examples stay together
RSpec.describe Amber::TestCase do
  let(:options) { Amber::Options.new }
  let(:run) { Amber::Run.new(options) }

  def command_case(command)
    described_class.new(
      'factory/case/child/child.yaml',
      {
        'name' => 'child',
        'purpose' => 'run a command',
        'steps' => [{ 'command' => command, 'confirm' => 'ran', 'expectation' => 'done' }]
      },
      run
    )
  end

  it 'does not run step commands during a dry run' do
    Dir.mktmpdir do |dir|
      marker = File.join(dir, 'ran')

      command_case("touch #{marker}").process

      expect(File).not_to exist(marker)
    end
  end

  it 'runs step commands when the run executes' do
    options.data[:dryrun] = false

    Dir.mktmpdir do |dir|
      marker = File.join(dir, 'ran')

      command_case("touch #{marker}").process

      expect(File).to exist(marker)
    end
  end
end
# rubocop:enable Metrics/BlockLength -- lifecycle examples stay together
