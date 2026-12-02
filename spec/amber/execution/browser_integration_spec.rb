# frozen_string_literal: true

RSpec.describe 'Amber browser integration', browser: true do
  browsers = ENV.fetch('AMBER_BROWSER_ONLY', 'Chrome Brave Edge Firefox').split
  browsers.each do |browser_name|
    it "starts #{browser_name}, loads a local page, and shuts down" do
      factory = Amber::Execution::BrowserFactory.new
      skip "#{browser_name} driver is not installed" unless factory.driver_available?(browser_name)

      browser = factory.start(browser_name)
      browser.goto('data:text/html,<title>Amber browser fixture</title><h1>Amber</h1>')

      expect(browser.title).to eq('Amber browser fixture')
      expect(browser.h1.text).to eq('Amber')
    ensure
      browser&.quit
    end
  end
end
