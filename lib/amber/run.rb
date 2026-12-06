# frozen_string_literal: true

module Amber
  # One walk of a factory. CLI flags stay on Options. The pool, factories,
  # and adapters for this walk live here.
  class Run
    MODES = %i[dry_run simulate execute].freeze
    SERVICES = %i[
      adapter_registry browser_factory web_adapter_factory
      web_session_pool ocr_engine navigation_adapter
    ].freeze

    attr_reader :options, :included_failures
    attr_accessor :requirement_list
    attr_accessor(*SERVICES)

    def initialize(options = Options.new, **services)
      unknown = services.keys - SERVICES
      raise ArgumentError, "Unknown run service: #{unknown.join(', ')}" unless unknown.empty?

      @options = options
      @included_failures = []
      services.each { |name, value| public_send(:"#{name}=", value) }
    end

    # :simulate wins when both flags are set, matching the previous run? order.
    def mode
      return :simulate if options.simulate?
      return :dry_run if options.dryrun?

      :execute
    end
  end
end
