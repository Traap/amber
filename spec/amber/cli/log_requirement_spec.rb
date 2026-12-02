# frozen_string_literal: true

# {{{ Required files.

require 'amber'

# -------------------------------------------------------------------------- }}}
# {{{ Requirement options.
#
# [--requirement | -r]
#
# -------------------------------------------------------------------------- }}}
# {{{ Requirement tests.

describe 'Amber CLO Requirements' do
  describe '--log-requirement' do
    it 'was not used.' do
      options = Amber::CommandLineOptions.parse(['--nodryrun'])
      expect(options.log_requirement?).to be(false)
    end
  end

  describe '--log-requirement' do
    it 'has been used from the command line.' do
      options = Amber::CommandLineOptions.parse(['--log-requirement'])
      expect(options.log_requirement?).to be(true)
    end
  end

  describe '-r' do
    it 'has been used from the command line.' do
      options = Amber::CommandLineOptions.parse(['-r'])
      expect(options.log_requirement?).to be(true)
    end
  end
end

# -------------------------------------------------------------------------- }}}
