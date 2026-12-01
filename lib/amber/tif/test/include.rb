# frozen_string_literal: true

require 'amber/tif/test'
require 'amber/tif/structure/factory_structure'
require 'amber/workflow'

module Amber
  # A YAML directive to include another factory file in this run.
  class Include < Amber::Test
    # An included factory recorded a failed step.
    class ChildFailure < StandardError; end

    def initialize(data, run)
      super(nil, 'Include', data, run)
    end

    def echo_to_sysout; end

    def run_command
      files = included_files
      record_included_files(files)
      failed = failed_files(files)
      return if failed.empty?

      raise ChildFailure, "Included factory failed: #{failed.join(', ')}"
    end

    private

    def failed_files(files)
      failed = []
      Amber::Workflow.new(@options, run: @run).walk(files) do |nodes|
        nodes.each { |node| failed << node.filename if failed_node?(node) }
      end
      failed
    end

    def failed_node?(node)
      target = node.respond_to?(:decoratee) ? node.decoratee : node
      return false unless target.respond_to?(:results)

      Array(target.results).any?(&:failed?)
    end

    def included_files
      @data.each_with_object([]) do |(key, value), files|
        if %w[plan suite case file].include?(key)
          files.concat(paths_for(key, value))
        else
          @folder = value
        end
      end
    end

    def paths_for(key, value)
      include_names(value).map { |name| factory_path(key, qualify(name)) }
    end

    def qualify(name)
      @folder.nil? ? name : "#{@folder}/#{name}"
    end

    def factory_path(key, name)
      return name if key == 'file'

      Amber::FactoryStructure.public_send(:"#{key}_name", name)
    end

    def include_names(name)
      Array(name).map { |entry| include_name(entry) }
    end

    def include_name(entry)
      entry.is_a?(Hash) ? entry.fetch('name') : entry.to_s
    end

    def record_included_files(files)
      return unless @options.log_command?

      files.each { |file| Amber::TestEvidence.record_amber_command(file, @options) }
    end
  end
end
