# frozen_string_literal: true

module Amber
  module Execution
    # One action, target, and parameter mapping for browser and navigation steps.
    class ActionStep
      attr_reader :action, :target, :parameters

      def self.from_hash(hash)
        data = hash.to_h.transform_keys(&:to_sym)
        new(action: data[:action], target: data[:target], parameters: data[:parameters] || {})
      end

      def initialize(action:, target: nil, parameters: {})
        @action = action
        @target = target
        @parameters = parameters.to_h.transform_keys(&:to_sym)
      end

      def parameter(name)
        @parameters[name.to_sym]
      end
    end
  end
end
