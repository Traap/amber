# frozen_string_literal: true

module Amber
  module Execution
    # Immutable, application-neutral representation of a YAML web case.
    class WebCase
      attr_reader :browser, :configuration, :steps, :target, :input, :navigation_file, :input_root

      def self.from_yaml(data)
        web = data.fetch('web')
        new(
          browser: web.fetch('browser'),
          configuration: web.fetch('configuration', {}),
          target: web['target'],
          input: web.fetch('input', {}),
          steps: data.fetch('steps'),
          navigation_file: web['navigation_file'],
          input_root: web.fetch('input_root', 'config/input')
        )
      end

      def initialize(browser:, steps:, configuration: {}, target: nil, input: {}, navigation_file: nil,
                     input_root: 'config/input')
        @browser = browser.to_s
        @configuration = configuration.transform_keys(&:to_sym).freeze
        @target = target
        @input = input.dup.freeze
        @navigation_file = navigation_file
        @input_root = input_root
        @steps = resolve_steps(steps).freeze
        validate!
      end

      private

      def resolve_steps(raw_steps)
        raw_steps.each_with_index.map do |step, index|
          resolve_step(symbolize_mapping(step), index.zero?)
        end
      end

      def resolve_step(step, first)
        return resolve_group(step, first) if step[:actions]

        resolve_action(step, @input)
      end

      def resolve_group(step, first)
        input = group_input(step)
        actions = step.fetch(:actions).map { |action| resolve_action(action, input) }
        actions.unshift(action: 'navigate', target: @target) if first && @target
        step.merge(action: 'group', parameters: group_parameters(step, actions))
      end

      def group_input(step)
        input = step.fetch(:input, {})
        raise ArgumentError, 'Grouped web step input must be a mapping' unless input.is_a?(Hash)

        input
      end

      def group_parameters(step, actions)
        (step[:parameters] || {}).merge(actions: actions, record: step[:record])
      end

      def resolve_action(step, input)
        parameters = step[:parameters] || {}
        return fill_step(step, parameters, input) if step[:action].to_s == 'fill'
        return input_step(step, parameters, input) if step[:action].to_s == 'input'

        step
      end

      def fill_step(step, parameters, input)
        return step if parameters.key?(:values)

        step.merge(parameters: parameters.merge(values: input))
      end

      def input_step(step, parameters, input)
        return step if parameters.key?(:value)

        target = step[:target].to_s
        raise ArgumentError, "Web input is not defined for target: #{target}" unless input.key?(target)

        step.merge(parameters: parameters.merge(value: input.fetch(target)))
      end

      def symbolize_mapping(mapping)
        mapping.to_h { |key, value| [key.to_sym, symbolize_child(key, value)] }
      end

      def symbolize_child(key, value)
        case key.to_s
        when 'parameters' then symbolize_parameters(value || {})
        when 'actions' then Array(value).map { |action| symbolize_mapping(action) }
        else value
        end
      end

      def symbolize_parameters(parameters)
        parameters.to_h do |key, value|
          child = key.to_s == 'actions' ? value.map { |action| symbolize_mapping(action) } : value
          [key.to_sym, child]
        end
      end

      def validate!
        raise ArgumentError, 'Web case browser must not be empty' if @browser.empty?
        raise ArgumentError, 'Web case configuration must be a mapping' unless @configuration.is_a?(Hash)
        raise ArgumentError, 'Web case input must be a mapping' unless @input.is_a?(Hash)
        raise ArgumentError, 'Web case steps must be an array' unless @steps.is_a?(Array)

        validate_relative_path(@navigation_file) if @navigation_file
        validate_relative_path(@input_root)
      end

      def validate_relative_path(path)
        raise ArgumentError, 'Web case factory paths must be relative' if Pathname.new(path.to_s).absolute?
      end
    end

    # Executes a web case using only injected session, adapter, and steps.
    class WebCaseRunner
      attr_reader :session, :adapter

      def initialize(session:, adapter:)
        @session = session
        @adapter = adapter
      end

      def run(steps, context: nil)
        adapter.start(session)
        steps.map do |step|
          if block_given?
            yield(step)
          else
            adapter.execute(step, context)
          end
        end
      ensure
        adapter.close(session)
      end
    end
  end
end
