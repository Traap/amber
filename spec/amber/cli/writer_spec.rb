# frozen_string_literal: true

# {{{ Required files.

require 'amber'

# -------------------------------------------------------------------------- }}}
# {{{ Writer options.
#
# [-w | --writer]
#
# [Ascii | LaTeX]
#
# -------------------------------------------------------------------------- }}}
# {{{ Writer tests short commands.

describe 'Amber CLO Writer Short' do
  it '-w  has not been used.' do
    options = Amber::Options.new
    expect(options.writer).to eq('LaTeX')
  end

  it '-wAscii has been used from the command line.' do
    options = Amber::CommandLineOptions.parse(['-wAscii'])
    expect(options.writer).to eq('Ascii')
  end

  it '-w Ascii has been used from the command line.' do
    options = Amber::CommandLineOptions.parse(['-w', 'Ascii'])
    expect(options.writer).to eq('Ascii')
  end

  it '-wLaTeX has been used from the command line.' do
    options = Amber::CommandLineOptions.parse(['-wLaTeX'])
    expect(options.writer).to eq('LaTeX')
  end

  it '-w LaTeX has been used from the command line.' do
    options = Amber::CommandLineOptions.parse(['-w', 'LaTeX'])
    expect(options.writer).to eq('LaTeX')
  end
end

# -------------------------------------------------------------------------- }}}
# {{{ Writer tests long commands.

describe 'Amber CLO Writer Long' do
  it '--writer has not been used.' do
    options = Amber::Options.new
    expect(options.writer).to eq('LaTeX')
  end

  it '--writer=Ascii has been used from the command line.' do
    options = Amber::CommandLineOptions.parse(['--writer=Ascii'])
    expect(options.writer).to eq('Ascii')
  end

  it '--writer Ascii has been used from the command line.' do
    options = Amber::CommandLineOptions.parse(['--writer', 'Ascii'])
    expect(options.writer).to eq('Ascii')
  end

  it '--writer=LaTeX has been used from the command line.' do
    options = Amber::CommandLineOptions.parse(['--writer=LaTeX'])
    expect(options.writer).to eq('LaTeX')
  end

  it '--writer LaTeX has been used from the command line.' do
    options = Amber::CommandLineOptions.parse(['--writer', 'LaTeX'])
    expect(options.writer).to eq('LaTeX')
  end
end

# -------------------------------------------------------------------------- }}}
