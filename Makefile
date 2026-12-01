# Release and docs helpers. See .llm/releases.md and the "Cutting a
# release" section of docs/src/content/docs/guides/site.md.

.PHONY: release-prep release-tag docs

# On branch vX.Y.Z, before the PR: make release-prep VERSION=X.Y.Z
release-prep:
	./src/scripts/release.sh prep $(VERSION)

# On main, after the release PR is merged: make release-tag
release-tag:
	./src/scripts/release.sh tag

# Regenerate the Emacs docs pages and build the site.
docs:
	./src/scripts/org_to_md.sh
	yarn --cwd docs build
