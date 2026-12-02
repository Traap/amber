# frozen_string_literal: true

# {{{ language options

require 'amber'

# [-l | --language]
#
# [ zz | cs | da | de | en | en-US | es | fi | fr | fr-ca | fr-eu | ga | hu | it
# | nl | no | pl | pt | ro | ru | sk | sv]
# -------------------------------------------------------------------------- }}}
# {{{ 5 possible language option permutations:

# rubocop:disable Metrics/BlockLength -- legacy CLI fixture
shared_examples 'Amber CLO language parameter' do |code, language_name|
  # rubocop:enable Metrics/BlockLength -- legacy CLI fixture
  context "--language=#{code}" do
    it "returns #{language_name} when run with double dash and equal sign" do
      options = Amber::CommandLineOptions.parse(["--language=#{code}"])
      expect(options.language).to eq(language_name)
      expect(options.language?).to be(true)
    end
  end

  context "--language #{code}" do
    it "returns #{language_name} when run with double dash and a space" do
      options = Amber::CommandLineOptions.parse(['--language', code])
      expect(options.language).to eq(language_name)
      expect(options.language?).to be(true)
    end
  end

  context "-l#{code}" do
    it "returns #{language_name} when run with dash and no space" do
      options = Amber::CommandLineOptions.parse(["-l#{code}"])
      expect(options.language).to eq(language_name)
      expect(options.language?).to be(true)
    end
  end

  # The "-l=#{code}" examples fail in rspec with ['-l=#{code}'] as invalid
  # parameter. They have been removed.

  context "-l #{code}" do
    it "returns #{language_name} when run with dash and a space" do
      options = Amber::CommandLineOptions.parse(['-l', code])
      expect(options.language).to eq(language_name)
      expect(options.language?).to be(true)
    end
  end
end

# -------------------------------------------------------------------------- }}}
# {{{ The acutal Amber CLO Language tests.

describe 'Amber CLO Language' do
  context 'no -l' do
    it 'has not been used.' do
      options = Amber::CommandLineOptions.parse([])
      expect(options.language).to eq('zz')
      expect(options.language?).to be(false)
    end
  end

  describe 'with unknown language' do
    [
      ['--language', 'XX'],
      ['--language=XX'],
      ['-l', 'XX'],
      ['-lXX']
    ].each do |argv|
      it "rejects #{argv.join(' ')}" do
        expect { Amber::CommandLineOptions.parse(argv) }
          .to raise_error(OptionParser::InvalidArgument, /invalid argument/)
      end
    end
  end

  Amber::Language::CODE.each do |code, language_name|
    it_behaves_like 'Amber CLO language parameter', code, language_name
  end
end

# -------------------------------------------------------------------------- }}}
