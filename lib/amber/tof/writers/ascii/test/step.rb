# frozen_string_literal: true

# {{{ Required files.

require 'amber/tof/writers/ascii/test'

# -------------------------------------------------------------------------- }}}
module Amber
  # {{{ Decorate test step output with Ascii text. }}}
  class AsciiTestStep < Amber::AsciiTest
    # {{{ initialize

    def initialize(decoratee)
      super(decoratee)
      @test_result = 'FAIL'
    end

    # ---------------------------------------------------------------------- }}}
    # {{{ echo_to_sysout

    def echo_to_sysout
      @handle.write "         Step: #{@decoratee.number}\n"
      @handle.write "      Confirm: #{@decoratee.confirm}\n"
      @handle.write "         Input: #{@decoratee.input}\n" if @decoratee.input
      @handle.write "      Command: #{@decoratee.description}\n"
      @decoratee.echo_to_sysout
    end

    # ---------------------------------------------------------------------- }}}
    # {{{ run_command

    def run_command
      time_start = Time.new
      result = @decoratee.run_command
      @test_result, output = result.status_report
      record_results(time_start, Time.new, output, result.evidence)
    end

    # ---------------------------------------------------------------------- }}}
    # {{{ record_results

    def record_results(time_start, time_end, output, evidence)
      @handle.write "  Execution start: #{time_start.strftime('%b %d, %Y %T.%6N')}\n"
      @handle.write "  Execution end: #{time_end.strftime('%b %d, %Y %T.%6N')}\n"
      @handle.write "  Test Result: #{@test_result}\n"
      @handle.write "     Evidence: #{evidence}\n"
      @handle.write "#{output}\n"
      @handle.flush
    end

    # ---------------------------------------------------------------------- }}}
    # {{{ teardown

    def teardown
      Amber::TestEvidence.record_test_case_status(
        @decoratee.filename, @decoratee.number, @test_result, @decoratee.options
      )
      method(:teardown).super_method.call
    end

    # ---------------------------------------------------------------------- }}}
  end
end
