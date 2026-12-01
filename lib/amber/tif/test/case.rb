# frozen_string_literal: true

require 'amber/tif/test'
require 'amber/tif/test/step'
require 'amber/execution/browser_actions'
require 'amber/execution/browser_factory'
require 'amber/execution/web_case'
require 'amber/execution/web_session'
require 'amber/execution/web_session_pool'
require 'amber/execution/ocr_actions'
require 'amber/execution/factory_file_resolver'
require 'amber/execution/navigation'
require 'amber/tof/writers/writer_factory'

module Amber
  # A test case is a collection of one or more test steps.
  class TestCase < Amber::Test
    attr_reader :results

    def initialize(filename, data, run)
      super('Test Case', filename, data, run)
    end

    def run_command
      writers = step_writers
      @results = web_execute? ? run_web_writers(writers) : record_steps(writers)
    end

    # Loads consumer-owned YAML input below the configured factory input root.
    def navigation_input(filename)
      resolver = factory_file_resolver
      path = resolver.resolve(File.join(web_definition.input_root, filename.to_s))
      YAML.safe_load_file(path) || {}
    end

    private

    def step_writers
      prepare_web_steps
      directory = case_directory
      case_steps.each_with_index.map { |step, index| writer_for(step, index, directory) }
    end

    def writer_for(step, index, workingdir)
      Amber::WriterFactory.get_test_step(
        @filename, @data, @run, step, index + 1, workingdir
      )
    end

    def prepare_web_steps
      return unless web_definition

      validate_web_steps
      validate_web_navigation
    end

    def case_steps
      web_definition ? web_definition.steps : @data.fetch('steps')
    end

    def web_definition
      return @web_definition if defined?(@web_definition)

      @web_definition = @data.key?('web') ? Amber::Execution::WebCase.from_yaml(@data) : nil
    end

    def web_execute?
      web_definition && @run.mode == :execute
    end

    def record_steps(writers, adapter = nil)
      writers.map { |writer| record_step(writer, adapter) }
    end

    def record_step(writer, adapter)
      writer.decoratee.execution_adapter = adapter if adapter
      writer.process
      writer.decoratee.last_result
    end

    def run_web_writers(writers)
      session = web_session(web_definition)
      adapter = web_adapter(session)
      runner = Amber::Execution::WebCaseRunner.new(session: session, adapter: adapter)
      runner.run(writers, context: self) { |writer| record_step(writer, adapter) }
    end

    # rubocop:disable Metrics/MethodLength -- selects pooled or owned lifecycle
    def web_session(definition)
      if @run.web_session_pool
        return @run.web_session_pool.session(
          browser: definition.browser,
          configuration: definition.configuration,
          output_directory: web_output_directory
        )
      end

      Amber::Execution::WebSession.new(
        browser_factory: @run.browser_factory || Amber::Execution::BrowserFactory.new,
        browser: definition.browser,
        configuration: definition.configuration,
        output_directory: web_output_directory
      )
    end
    # rubocop:enable Metrics/MethodLength

    def web_output_directory
      filename = File.expand_path(@filename)
      relative = filename.sub("#{Dir.pwd}#{File::SEPARATOR}", '')
      root = Amber::TestEvidence.assemble_test_output_root(@options)
      File.join(root, File.dirname(relative))
    end

    def web_adapter(session)
      return @run.web_adapter_factory.call(session) if @run.web_adapter_factory

      registry = @run.adapter_registry
      return registry.fetch(:web) if registry&.registered?(:web)

      attach_navigation(browser_web_adapter(session))
    end

    def browser_web_adapter(session)
      browser_actions = Amber::Execution::BrowserActions.new(session, fixture_resolver: factory_file_resolver)
      handlers = browser_actions.handlers
      handlers.merge!(Amber::Execution::OcrActions.new(session, @run.ocr_engine).handlers) if @run.ocr_engine
      adapter = Amber::Execution::WebAdapter.new(handlers)
      browser_actions.adapter = adapter
      adapter
    end

    def attach_navigation(adapter)
      file = web_definition.navigation_file
      return adapter unless file

      navigation = Amber::Execution::Navigation.load(factory_file_resolver.resolve(file))
      register_teleport(adapter, navigation)
      adapter
    end

    def register_teleport(adapter, navigation)
      adapter.register(
        :teleport,
        Amber::Execution::NavigationRunner.new(
          navigation: navigation,
          action_adapter: adapter,
          navigation_adapter: @run.navigation_adapter
        ).method(:execute)
      )
    end

    def factory_file_resolver
      Amber::Execution::FactoryFileResolver.new(report_dir: @options.report_dir)
    end

    def validate_web_steps
      case_steps.each_with_index do |step, index|
        next if step[:type].to_s == 'web'

        raise ArgumentError, "Web case step #{index + 1} must have type: web"
      end
    end

    def validate_web_navigation
      file = web_definition.navigation_file
      return unless file

      resolver = factory_file_resolver
      navigation = Amber::Execution::Navigation.load(resolver.resolve(file))
      case_steps.each { |step| validate_teleport(navigation, resolver, step) }
    end

    def validate_teleport(navigation, resolver, step)
      return unless step[:action].to_s == 'teleport'

      parameters = step[:parameters] || {}
      navigation.route(from: parameters[:from], to: step[:target])
      input = parameters[:input]
      resolver.resolve(File.join(web_definition.input_root, input.to_s)) if input
    end

    def case_directory
      File.dirname(located_case_file)
    end

    def located_case_file
      path = @filename.to_s
      path = File.join(@options.report_dir, path) if @options.report_dir && !Pathname.new(path).absolute?
      File.expand_path(path)
    end
  end
end
