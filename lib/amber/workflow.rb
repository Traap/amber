# frozen_string_literal: true

# {{{ Workflow orchestration.

# This class orchestrates the Amber workflow.  YAML files are read and parsed
# into Test Plans, Test Suites, Test Cases, and Test Includes.  Each Test object
# is then processed.

# -------------------------------------------------------------------------- }}}
# {{{ Required files.

require 'amber/tif/test/case'
require 'amber/tif/test/include'
require 'amber/tif/test/plan'
require 'amber/tif/test/suite'
require 'amber/execution/web_session_pool'
require 'amber/tof/writers/writer_factory'
require 'amber/workflow'

# -------------------------------------------------------------------------- }}}
module Amber
  # {{{ Run the Amber workflow. }}}
  class Workflow
    # {{{ initializ

    def initialize(options, run: nil)
      @run = run || Amber::Run.new(options)
      @options = @run.options
      @yaml_file = nil
      @filename = nil
    end

    # ---------------------------------------------------------------------- }}}
    # {{{ orchestrate

    def orchestrate
      load_requirements if Array(@options.data[:files]).any?
      open_session_pool
      walk(@options.data[:files])
      raise_included_failures
    ensure
      @run.web_session_pool&.close
      @run.web_session_pool = nil
    end

    # Walk factory files on this run. Does not open or close the browser pool.
    # An included failure is remembered so later files still run.
    def walk(files)
      Array(files).each do |filename|
        parse_yaml_file(filename)
        process_nodes
        yield @test if block_given?
      end
    end

    # ---------------------------------------------------------------------- }}}
    # {{{ parse_yaml_fil

    def parse_yaml_file(filename)
      @test = []
      @filename = filename
      @yaml_file = YAML.safe_load_file(input_path(@filename))
      validate_yaml_file
      process_yaml_file
    end

    def input_path(filename)
      return filename if @options.report_dir.nil? || File.absolute_path(filename) == filename

      File.join(@options.report_dir, filename)
    end

    # ---------------------------------------------------------------------- }}}
    # {{{ validate_yaml_file

    def validate_yaml_file
      return if @yaml_file.is_a?(Hash) && !@yaml_file.empty?

      raise ArgumentError, "#{@filename} must contain a YAML mapping."
    end

    # ---------------------------------------------------------------------- }}}
    # {{{ process_yaml_file

    def process_yaml_file
      @yaml_file.each do |key, value|
        validate_key(key, value)
      end
    end

    # ---------------------------------------------------------------------- }}}
    # {{{ validate_key

    def validate_key(key, value)
      raise ArgumentError, "#{@filename} contains unsupported key: #{key}" unless %w[plan suite case includes].include? key

      process_command(key, value)
    end

    # ---------------------------------------------------------------------- }}}
    # {{{ process_command

    def process_command(key, value)
      case key
      when 'plan'
        @test << get_test_plan(value)
      when 'suite'
        @test << get_test_suite(value)
      when 'case'
        @test << get_test_case(value)
      else
        get_include(value)
      end
    end

    # ---------------------------------------------------------------------- }}}
    # {{{ get_test_plan

    def get_test_plan(value)
      Amber::WriterFactory.get_test_plan(@filename, value, @run)
    end

    # ---------------------------------------------------------------------- }}}
    # {{{ get_test_suite

    def get_test_suite(value)
      Amber::WriterFactory.get_test_suite(@filename, value, @run)
    end

    # ---------------------------------------------------------------------- }}}
    # {{{ get_test_case

    def get_test_case(value)
      Amber::WriterFactory.get_test_case(@filename, value, @run)
    end

    # ---------------------------------------------------------------------- }}}
    # {{{ get_include

    def get_include(value)
      value.each do |node|
        @test << Include.new(node, @run)
      end
    end

    # ---------------------------------------------------------------------- }}}

    private

    def load_requirements
      return if @run.requirement_list

      @run.requirement_list = Amber::RequirementList.load(Amber::RequirementList.path_for(@options))
    end

    def process_nodes
      @test.each do |node|
        node.process
      rescue Amber::Include::ChildFailure => e
        @run.included_failures << e.message
      end
    end

    def raise_included_failures
      return if @run.included_failures.empty?

      raise Amber::Include::ChildFailure, @run.included_failures.uniq.join("\n")
    end

    def open_session_pool
      return if @run.web_session_pool

      @run.browser_factory ||= Amber::Execution::BrowserFactory.new
      @run.web_session_pool = Amber::Execution::WebSessionPool.new(
        browser_factory: @run.browser_factory
      )
    end
  end
end
