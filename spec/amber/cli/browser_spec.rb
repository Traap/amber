# frozen_string_literal: true

# {{{ Required files.

require 'amber'

# -------------------------------------------------------------------------- }}}
# {{{ Browser options.
#
# [-b | --browser]
#
# [None | Chrome | Edge | Firefox | IE | Opera]
#
# -------------------------------------------------------------------------- }}}
# {{{ Browser tests.

# rubocop:disable Metrics/BlockLength -- legacy CLI fixture
describe 'Amber CLO Browser' do
  describe '--browser=Chrome' do
    it 'has been used from the command line.' do
      options = Amber::CommandLineOptions.parse(['--browser=Chrome'])
      expect(options.browser).to eq('Chrome')
    end
  end

  describe '--browser Chrome' do
    it 'has been used from the command line.' do
      options = Amber::CommandLineOptions.parse(['--browser', 'Chrome'])
      expect(options.browser).to eq('Chrome')
    end
  end

  describe '-bChrome' do
    it 'has been used from the command line.' do
      options = Amber::CommandLineOptions.parse(['-b', 'Chrome'])
      expect(options.browser).to eq('Chrome')
    end
  end

  describe '--browser=Firefox' do
    it 'has been used from the command line.' do
      options = Amber::CommandLineOptions.parse(['--browser=Firefox'])
      expect(options.browser).to eq('Firefox')
    end
  end

  describe '--browser Firefox' do
    it 'has been used from the command line.' do
      options = Amber::CommandLineOptions.parse(['--browser', 'Firefox'])
      expect(options.browser).to eq('Firefox')
    end
  end

  describe '-bFirefox' do
    it 'has been used from the command line.' do
      options = Amber::CommandLineOptions.parse(['-b', 'Firefox'])
      expect(options.browser).to eq('Firefox')
    end
  end

  describe '--browser=IE' do
    it 'has been used from the command line.' do
      options = Amber::CommandLineOptions.parse(['--browser=IE'])
      expect(options.browser).to eq('IE')
    end
  end

  describe '--browser IE' do
    it 'has been used from the command line.' do
      options = Amber::CommandLineOptions.parse(['--browser', 'IE'])
      expect(options.browser).to eq('IE')
    end
  end

  describe '-bIE' do
    it 'has been used from the command line.' do
      options = Amber::CommandLineOptions.parse(['-b', 'IE'])
      expect(options.browser).to eq('IE')
    end
  end

  describe '--browser=Opra' do
    it 'has been used from the command line.' do
      options = Amber::CommandLineOptions.parse(['--browser=Opera'])
      expect(options.browser).to eq('Opera')
    end
  end

  describe '--browser Opra' do
    it 'has been used from the command line.' do
      options = Amber::CommandLineOptions.parse(['--browser', 'Opera'])
      expect(options.browser).to eq('Opera')
    end
  end

  describe '-bOpra' do
    it 'has been used from the command line.' do
      options = Amber::CommandLineOptions.parse(['-b', 'Opera'])
      expect(options.browser).to eq('Opera')
    end
  end
end
# rubocop:enable Metrics/BlockLength -- legacy CLI fixture

# -------------------------------------------------------------------------- }}}
