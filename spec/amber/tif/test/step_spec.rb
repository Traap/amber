# frozen_string_literal: true

# rubocop:disable Metrics/BlockLength -- lifecycle examples stay together
RSpec.describe Amber::TestStep do
  let(:options) { Amber::Options.new }
  let(:run) { Amber::Run.new(options) }

  def command_step(command)
    described_class.new(
      'factory/case/child/child.yaml',
      { 'name' => 'child' },
      run,
      { 'command' => command, 'confirm' => 'ran', 'expectation' => 'done' },
      1,
      nil
    )
  end

  it 'builds the command and does not run it during a dry run' do
    step = command_step('echo amber-step')

    expect(step.command).to start_with('echo amber-step')
    step.process
    expect(step.last_result).to be_nil
  end

  it 'runs the command when the run executes' do
    options.data[:dryrun] = false
    step = command_step('echo amber-step')

    step.process

    expect(step.last_result).to be_passed
    expect(step.last_result.stdout).to include('amber-step')
  end

  it 'echoes the command and does not run it during simulation' do
    options.data[:simulate] = true
    options.data[:dryrun] = false

    Dir.mktmpdir do |dir|
      marker = File.join(dir, 'ran')
      step = command_step("touch #{marker}")

      expect(step.command).to start_with("echo touch #{marker}")
      step.process

      expect(File).not_to exist(marker)
      expect(step.last_result).to be_passed
    end
  end
end
# rubocop:enable Metrics/BlockLength -- lifecycle examples stay together
