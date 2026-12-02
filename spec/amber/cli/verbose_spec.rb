# frozen_string_literal: true

# {{{ Required files.

require 'amber'

# -------------------------------------------------------------------------- }}}
# {{{ Verbose options.
# [-v | --verbose]
#
# -------------------------------------------------------------------------- }}}
# {{{ Verbose tests.

describe 'Amber CLO Verbose' do
  describe 'no -v' do
    it 'has not been used.' do
      options = Amber::Options.new
      expect(options.verbose?).to be(false)
    end
  end

  describe '-v' do
    it 'has been used from the command line.' do
      options = Amber::CommandLineOptions.parse(['-v'])
      expect(options.verbose?).to be(true)
    end
  end

  describe '--verbose' do
    it 'has been used from the command line.' do
      options = Amber::CommandLineOptions.parse(['--verbose'])
      expect(options.verbose?).to be(true)
    end
  end
end

# -------------------------------------------------------------------------- }}}
