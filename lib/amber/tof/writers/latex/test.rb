# frozen_string_literal: true

# {{{ Required files.

require 'amber/tif/test'
require 'amber/tof/testevidence'
require 'amber/tof/writers/latex/string_to_latex'

# -------------------------------------------------------------------------- }}}
module Amber
  # Base class used to decorate output with LaTeX text.
  class LaTeXTest < Amber::Test
    # {{{ Attributes

    attr_reader :decoratee, :macro

    # ---------------------------------------------------------------------- }}}
    # {{{ initialize

    def initialize(decoratee, macro = nil, outline_level: nil)
      super(decoratee.type, decoratee.filename, decoratee.data, decoratee.run)
      @macro         = macro
      @outline_level = outline_level
      @decoratee     = decoratee
      @handle        = nil
      apply_decoratee
    end

    # ---------------------------------------------------------------------- }}}
    # {{{ apply_decoratee

    def apply_decoratee
      @command     = @decoratee.command
      # @data        = @decoratee.data
      # @filename    = @decoratee.filename
      @name        = @decoratee.name
      # @options     = @decoratee.options
      @purpose     = @decoratee.purpose
      @requirement = @decoratee.requirement
      # @type        = @decoratee.type
    end

    # ---------------------------------------------------------------------- }}}
    # {{{ setup

    def setup
      Amber::TestEvidence.record_test_name(@macro, @decoratee.options) unless @macro.nil?
      @handle = Amber::TestEvidence.open_log_file(@decoratee.filename,
                                                  @decoratee.options)
    end

    # ---------------------------------------------------------------------- }}}
    # {{{ echo_to_sysout

    def echo_to_sysout
      @decoratee.echo_to_sysout

      name = "#{@decoratee.type}: #{@decoratee.name}"
      @handle.write "\\#{@outline_level}{#{name}}\n"
      @handle.write "\\begin{description}[align=right,leftmargin=3.2cm,labelindent=3.0cm]\n"
      @handle.write "\\item[Purpose:] #{toLaTeX(@decoratee.purpose)}\n"
      @handle.write "\\item[Requirement:] #{toLaTeX(@decoratee.requirement)}\n" unless @decoratee.requirement.nil?
      @handle.write "\\end{description}\n"
      @handle.flush
    end

    # ---------------------------------------------------------------------- }}}
    # {{{ run_command

    def run_command
      @decoratee.run_command if @run.mode != :dry_run
    end

    # ---------------------------------------------------------------------- }}}
    # {{{ teardown

    def teardown
      Amber::TestEvidence.close_file(@handle)
      @handle = nil
    end

    # ---------------------------------------------------------------------- }}}
    # {{{ toLaTeX

    # rubocop:disable Naming/MethodName -- legacy writer API

    def toLaTeX(string)
      Amber::StringToLaTeX.convert(string)
    end
    # rubocop:enable Naming/MethodName -- legacy writer API

    # ---------------------------------------------------------------------- }}}
  end
end
