.PHONY: build test demo report clean

build:
	cabal build all

test:
	cabal test --test-show-details=direct

report: build
	cabal run -v0 envproof -- check --schema demo/.env.schema --format json demo/.env.development demo/.env.production > web/report-data.json
	@printf 'window.ENVPROOF_REPORT = ' > web/report-data.js
	@cat web/report-data.json >> web/report-data.js
	@printf ';\n' >> web/report-data.js
	@echo "Generated web/report-data.json and web/report-data.js"

demo: report
	@echo "Launching envproof web studio at http://localhost:4173 ..."
	@python3 -m http.server 4173 --directory web

clean:
	rm -rf dist-newstyle web/report-data.json web/report-data.js
