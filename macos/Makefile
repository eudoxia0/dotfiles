stow:
	stow --no-folding --adopt --target=/Users/eudoxia home

stop-apps:
	launchctl bootout gui/501 ~/Library/LaunchAgents/me.borretti.antenor.plist
	launchctl bootout gui/501 ~/Library/LaunchAgents/me.borretti.epoch.plist
	launchctl bootout gui/501 ~/Library/LaunchAgents/me.borretti.metauro.plist

start-apps:
	launchctl bootstrap gui/501 ~/Library/LaunchAgents/me.borretti.antenor.plist
	launchctl bootstrap gui/501 ~/Library/LaunchAgents/me.borretti.epoch.plist
	launchctl bootstrap gui/501 ~/Library/LaunchAgents/me.borretti.metauro.plist
