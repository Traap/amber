# frozen_string_literal: true

# {{{ Required files.

require 'amber/tif/test/case'
require 'amber/tif/test/plan'
require 'amber/tif/test/step'
require 'amber/tif/test/suite'

require 'amber/tof/writers/ascii/test'
require 'amber/tof/writers/ascii/test/step'

require 'amber/tof/writers/latex/test'
require 'amber/tof/writers/latex/test/step'
require 'amber/tof/writers/latex/utility'

require 'amber/cli/environment'
require 'amber/tof/writers/latex/environment'
require 'amber/tof/writers/ascii/environment'

# -------------------------------------------------------------------------- }}}
module Amber
  # {{{ Class WriteFactory documentation.
  #
  # Factory methods used to instantiate Test Plan, Test Suite, Test Cases, Test
  # Steps, and system environment LaTeX or Ascii decorator objects.
  #
  # ------------------------------------------------------------------------ }}}
  class WriterFactory
    # Outline level is data. Plan, suite, and case share one reporter.
    OUTLINE = {
      'Test Plan' => [:plan, 'subsection'],
      'Test Suite' => [:suite, 'subsubsection'],
      'Test Case' => [:case, 'subsubsection']
    }.freeze

    # {{{ get_test_plan

    def self.get_test_plan(filename, data, run)
      reporter(TestPlan.new(filename, data, run))
    end

    # ---------------------------------------------------------------------- }}}
    # {{{ get_test_suite

    def self.get_test_suite(filename, data, run)
      reporter(TestSuite.new(filename, data, run))
    end

    # ---------------------------------------------------------------------- }}}
    # {{{ get_test_case

    def self.get_test_case(filename, data, run)
      reporter(TestCase.new(filename, data, run))
    end

    def self.reporter(decoratee)
      return AsciiTest.new(decoratee) unless decoratee.run.options.writer == 'LaTeX'

      kind, level = OUTLINE.fetch(decoratee.type)
      LaTeXTest.new(decoratee, LaTeXUtility.macro(kind, decoratee), outline_level: level)
    end

    # ---------------------------------------------------------------------- }}}
    # {{{ get_test_step

    def self.get_test_step(filename, data, run, step, nbr, workingdir)
      decoratee = TestStep.new(filename, data, run, step, nbr, workingdir)
      if run.options.writer == 'LaTeX'
        LaTeXTestStep.new(decoratee)
      else
        AsciiTestStep.new(decoratee)
      end
    end

    # ---------------------------------------------------------------------- }}}
    # {{{ get_environment

    def self.get_environment(options)
      decoratee = Environment.new
      if options.writer == 'LaTeX'
        LaTeXEnvironment.new(decoratee, options)
      else
        AsciiEnvironment.new(decoratee, options)
      end
    end

    # ---------------------------------------------------------------------- }}}
  end
end
