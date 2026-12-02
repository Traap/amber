# frozen_string_literal: true

RSpec.describe 'Amber CLI help' do
  %w[-h --help].each do |flag|
    it "prints usage and exits successfully for #{flag}" do
      captured = nil

      expect do
        with_stdout do |io|
          captured = io
          Amber::CommandLineOptions.parse([flag])
        end
      end.to raise_error(SystemExit) { |error| expect(error.success?).to be(true) }

      expect(captured.string).to include('Usage: amber')
    end
  end
end
