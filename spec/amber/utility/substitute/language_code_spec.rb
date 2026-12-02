# frozen_string_literal: true

# {{{ Required files.

require 'amber'

# -------------------------------------------------------------------------- }}}
# {{{ ${language-code} substitution.
#
# These RSpec tests demonstrate Amber substitution capabilities related to the
# ${language-code} keyword.
#
# -------------------------------------------------------------------------- }}}
# {{{ ${language-code} substitution tests.

shared_examples 'Amber::Substitute.language_code' do |code, language_name|
  options = Amber::CommandLineOptions.parse(["--language=#{code}"])

  it "substitutes \${LANGUAGE-CODE} to #{code}" do
    expect(Amber::Substitute
      .language_code(options, '${LANGUAGE-CODE}')).to eql(code)
  end

  it "substitutes \${language-code} to #{code}" do
    expect(Amber::Substitute
      .language_code(options, '${language-code}')).to eql(code)
  end
end

describe 'YAML Language Code Substitutions' do
  Amber::Language::CODE.each do |code, language_name|
    it_behaves_like 'Amber::Substitute.language_code', code, language_name
  end
end

# -------------------------------------------------------------------------- }}}
