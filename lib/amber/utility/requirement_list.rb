# frozen_string_literal: true

require 'pathname'

module Amber
  # Requirements named by an input factory. Unknown keys are ignored.
  # A cited token that is absent from this list does not stop a run.
  # --list-claims reports those citations.
  class RequirementList
    KINDS = %w[user_need design_input].freeze
    STATUSES = %w[draft approved retired].freeze
    FIELDS = %w[identifier title description kind status].freeze
    FACTORY_FILE = File.join('requirement', 'requirements.yaml').freeze

    attr_reader :path, :entries

    def self.path_for(options)
      Amber::Execution::FactoryFileResolver.new(report_dir: options.report_dir).resolve(FACTORY_FILE)
    end

    def self.load(path)
      assert_readable(path)
      new(YAML.safe_load_file(path), path)
    rescue Psych::Exception => e
      raise ArgumentError, "#{path} is not the requirements document: #{e.message}"
    end

    def self.report(options)
      list = load(path_for(options))
      render(citations(options), list, options)
    end

    def initialize(data, path)
      @path = path
      @seen = {}
      @entries = parse_document(data)
      @known = @entries.to_h { |entry| [entry[:identifier], entry] }.freeze
    end

    def include?(identifier)
      @known.key?(identifier)
    end

    def identifiers
      @entries.map { |entry| entry[:identifier] }
    end

    class << self
      private

      def assert_readable(path)
        raise ArgumentError, "#{path} is missing" unless File.exist?(path)
        raise ArgumentError, "#{path} is unreadable" unless File.file?(path) && File.readable?(path)
      end

      def citations(options)
        factory_yaml(options).flat_map { |file| citations_in(file, options) }
      end

      def factory_yaml(options)
        root = File.expand_path(File.join(options.report_dir || Dir.pwd, 'factory'))
        %w[plan suite case].flat_map do |kind|
          Dir.glob(File.join(root, kind, '**', '*.yaml')).sort
        end
      end

      def citations_in(file, options)
        document = YAML.safe_load_file(file)
        return [] unless document.is_a?(Hash)

        %w[plan suite case].flat_map { |key| tokens_for(file, options, document[key]) }
      rescue Psych::Exception => e
        raise ArgumentError, "#{file} is unreadable: #{e.message}"
      end

      def tokens_for(file, options, node)
        return [] unless node.is_a?(Hash) && !node['requirement'].nil?

        text = Amber::Substitute.strings(file, options, node['requirement'].to_s)
        Array(Amber::Requirement.to_array(text)).map { |token| { file: file, token: token } }
      end

      def render(rows, list, options)
        lines = missing_lines(rows, list, options)
        lines << ''
        lines.concat(rows.map { |row| citation_line('cited', row, options) })
        "#{lines.join("\n")}\n"
      end

      def missing_lines(rows, list, options)
        missing = rows.reject { |row| list.include?(row[:token]) }
        return ['missing | (none)'] if missing.empty?

        missing.map { |row| citation_line('missing', row, options) }
      end

      def citation_line(label, row, options)
        "#{label} | #{row[:token]} | #{locate(row[:file], options)}"
      end

      def locate(file, options)
        root = File.expand_path(options.report_dir || Dir.pwd)
        Pathname.new(file).relative_path_from(root).to_s
      end
    end

    private

    # Unknown keys on the document and on each item are ignored.
    def parse_document(data)
      invalid('must be a YAML mapping') unless data.is_a?(Hash)

      items = data['requirements']
      invalid('requirements must be a list') unless items.is_a?(Array)
      items.map { |item| parse_entry(item) }.freeze
    end

    def parse_entry(item)
      invalid('each requirement must be a mapping') unless item.is_a?(Hash)

      entry = FIELDS.to_h { |field| [field.to_sym, field_value(item, field)] }
      assert_kind(entry[:kind])
      assert_status(entry[:status])
      assert_identifier(entry[:identifier])
      entry.freeze
    end

    def field_value(item, field)
      invalid("missing key: #{field}") unless item.key?(field)

      value = item[field]
      invalid("#{field} must be a non-empty string") unless non_empty_string?(value)
      value
    end

    def non_empty_string?(value)
      value.is_a?(String) && !value.strip.empty?
    end

    def assert_kind(kind)
      invalid('kind must be user_need or design_input') unless KINDS.include?(kind)
    end

    def assert_status(status)
      invalid('status must be draft, approved, or retired') unless STATUSES.include?(status)
    end

    def assert_identifier(identifier)
      invalid("identifier #{identifier} is repeated") if @seen[identifier]
      invalid("identifier #{identifier} is not a stable token") unless stable_token?(identifier)

      @seen[identifier] = true
    end

    def stable_token?(identifier)
      Amber::Requirement.to_array(identifier) == [identifier] && !identifier.match?(/\band\b/)
    end

    def invalid(message)
      raise ArgumentError, "#{@path} is not the requirements document: #{message}"
    end
  end
end
