# frozen_string_literal: true

# {{{ Required files.

require 'amber'

# -------------------------------------------------------------------------- }}}
# {{{ Browser keyword substitution.
#
# These RSpec tests demonstrate Amber substitution capabilities related to the
# ${browser} keyword.
#
# -------------------------------------------------------------------------- }}}
# {{{ Browser keyword substitution: Default.

describe 'YAML Browser Substitutions' do
  describe 'Amber::Substitute.browser' do
    it "can substitute ${BROWSER} to #{Amber::Browser::DEFAULT}" do
      options = Amber::CommandLineOptions.parse([])
      expect(Amber::Substitute
        .browser(options, '${BROWSER}')).to eql(Amber::Browser::DEFAULT)
    end

    it "can substitute ${browser} to #{Amber::Browser::DEFAULT}" do
      options = Amber::CommandLineOptions.parse([])
      expect(Amber::Substitute
        .browser(options, '${browser}')).to eql(Amber::Browser::DEFAULT)
    end
  end
end

# -------------------------------------------------------------------------- }}}
# {{{ Browser keyword substitution: Brave.

describe 'YAML Browser Substitutions' do
  describe 'Amber::Substitute.browser' do
    it 'can substitute ${BROWSER} to Brave' do
      options = Amber::CommandLineOptions.parse(['--browser', 'Brave'])
      expect(Amber::Substitute
        .browser(options, '${BROWSER}')).to eql('Brave')
    end
  end
end

# -------------------------------------------------------------------------- }}}
# {{{ Browser keyword substitution: Chrome.

describe 'YAML Browser Substitutions' do
  describe 'Amber::Substitute.browser' do
    it 'can substitute ${BROWSER} to Chrome' do
      options = Amber::CommandLineOptions.parse(['--browser', 'Chrome'])
      expect(Amber::Substitute
        .browser(options, '${BROWSER}')).to eql('Chrome')
    end
  end
end

# -------------------------------------------------------------------------- }}}
# {{{ Browser keyword substitution: Edge.

describe 'YAML Browser Substitutions' do
  describe 'Amber::Substitute.browser' do
    it 'can substitute ${browser} to Edge' do
      options = Amber::CommandLineOptions.parse(['--browser', 'Edge'])
      expect(Amber::Substitute
        .browser(options, '${browser}')).to eql('Edge')
    end
  end
end

# -------------------------------------------------------------------------- }}}
# {{{ Browser keyword substitution: Firefox.

describe 'YAML Browser Substitutions' do
  describe 'Amber::Substitute.browser' do
    it 'can substitute ${BROWSER} to Firefox' do
      options = Amber::CommandLineOptions.parse(['--browser', 'Firefox'])
      expect(Amber::Substitute
        .browser(options, '${BROWSER}')).to eql('Firefox')
    end
  end
end

# -------------------------------------------------------------------------- }}}
# {{{ Browser keyword substitution: IE.

describe 'YAML Browser Substitutions' do
  describe 'Amber::Substitute.browser' do
    it 'can substitute ${browser} to IE' do
      options = Amber::CommandLineOptions.parse(['--browser', 'IE'])
      expect(Amber::Substitute
        .browser(options, '${browser}')).to eql('IE')
    end
  end
end

# -------------------------------------------------------------------------- }}}
# {{{ Browser keyword substitution: Opera.

describe 'YAML Browser Substitutions' do
  describe 'Amber::Substitute.browser' do
    it 'can substitute ${BROWSER} to Opera' do
      options = Amber::CommandLineOptions.parse(['--browser', 'Opera'])
      expect(Amber::Substitute
        .browser(options, '${BROWSER}')).to eql('Opera')
    end
  end
end

# -------------------------------------------------------------------------- }}}
