# frozen_string_literal: true

# {{{ Required files.

require 'amber'

# -------------------------------------------------------------------------- }}}
# {{{ version options.
#
# [--version]
# -------------------------------------------------------------------------- }}}
# {{{ version test.

describe 'Amber CLO Version' do
  before(:all) do
    @version = '2.7.5.417'
  end

  describe 'no --version' do
    it "was not used. However the version number must match #{Amber::VERSION}" do
      expect(Amber::VERSION).to eql(@version)
    end
  end

  describe '--version' do
    it 'prints the version' do
      expect(with_stdout { Amber::CommandLineOptions.parse(['--version']) }).to include(@version)
    end
  end

  describe 'Version' do
    it 'has a version number' do
      expect(Amber::VERSION).not_to be nil
    end

    it "version number must match #{Amber::VERSION}" do
      expect(Amber::VERSION).to eql(@version)
    end
  end
end

# -------------------------------------------------------------------------- }}}
