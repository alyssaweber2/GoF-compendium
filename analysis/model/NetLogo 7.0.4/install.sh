#!/bin/sh

set -e

if [ $(/usr/bin/id -u) -ne 0 ]; then
  echo "This script must be run as root (i.e.: sudo ./install.sh)"
  exit 1
fi

if [ $# -ne 1 ]; then
  echo "You must provide one argument, the path to the desired installation directory."
  exit 1
fi

echo "Installing NetLogo-7.0.4 to $1..."
echo "Copying main directory."

cp -r . $1/NetLogo-7.0.4

echo "Creating .desktop file for NetLogo."

cat > /usr/share/applications/NetLogo-7.0.4.desktop << EOL
[Desktop Entry]
Version=1.0
Type=Application
Name=NetLogo 7.0.4
Exec=$1/NetLogo-7.0.4/bin/NetLogo
Icon=$1/NetLogo-7.0.4/icons/g
Terminal=false
Categories=Education;Science;Java
EOL

echo "Creating .desktop file for NetLogo3D."

cat > /usr/share/applications/NetLogo3D-7.0.4.desktop << EOL
[Desktop Entry]
Version=1.0
Type=Application
Name=NetLogo3D 7.0.4
Exec=$1/NetLogo-7.0.4/bin/NetLogo3D
Icon=$1/NetLogo-7.0.4/icons/g
Terminal=false
Categories=Education;Science;Java
EOL

echo "Creating .desktop file for HubNetClient."

cat > /usr/share/applications/HubNetClient-7.0.4.desktop << EOL
[Desktop Entry]
Version=1.0
Type=Application
Name=HubNetClient 7.0.4
Exec=$1/NetLogo-7.0.4/bin/HubNetClient
Icon=$1/NetLogo-7.0.4/icons/g
Terminal=false
Categories=Education;Science;Java
EOL

echo "Creating .desktop file for BehaviorSearch."

cat > /usr/share/applications/BehaviorSearch-7.0.4.desktop << EOL
[Desktop Entry]
Version=1.0
Type=Application
Name=BehaviorSearch 7.0.4
Exec=$1/NetLogo-7.0.4/bin/BehaviorSearch
Icon=$1/NetLogo-7.0.4/icons/g
Terminal=false
Categories=Education;Science;Java
EOL

echo "Updating .desktop file database."

update-desktop-database

echo "Installation complete!"
