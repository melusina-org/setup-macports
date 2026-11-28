# macports.sh — Functions for MacPorts

# Melusina Actions (https://github.com/melusina-org/setup-macports)
# This file is part of Melusina Actions.
#
# Copyright © 2022–2023 Michaël Le Barbier
# All rights reserved.

# This file must be used under the terms of the MIT License.
# This source file is licensed as described in the file LICENSE, which
# you should have received as part of this distribution. The terms
# are also available at https://opensource.org/licenses/MIT

: ${macports_owner:=$(id -u -n)}
: ${macports_group:=$(id -g -n)}
: ${macports_version:='2.12.7'}
: ${macports_prefix:='/opt/local'}

macports_install()
{
    install -o "${macports_owner}" -g "${macports_group}" "$@"
}

configuration_summary()
{
    cat <<SUMMARY
Package: $(make_package)
Prefix: ${macports_prefix}
Version: ${macports_version}
Variants: $(variants_document)
Ports: $(ports_document)
Sources: $(sources_document)
Path: ${PATH}
Parameter File: ${parameterfile}
SUMMARY
}

write_configuration()
{
    local pathname macos
    pathname="$2"

    macports_install -d -m 755 $(dirname "${pathname}")
    macports_install -m 644 /dev/null "${pathname}"

    if [ -f "$1" -a -r "$1" ]; then
	cp -f "$1" "${pathname}"
    elif [ "$1" = ':no-value' ]; then
	cat > "${pathname}" <<YAML
version: "${macports_version}"
prefix: "${macports_prefix}"
YAML
    else
	failwith '%s: Not a regular and readable file.' "$1"
    fi    

    with_group_presentation\
	'Configuration Summary'\
	configuration_summary
}

variants_document()
{
    if [ "$#" -eq 0 ]; then
	set -- "${macports_prefix}/etc/setup-macports.yaml"
    fi

    printf '# MacPorts system-wide global variants configuration file.\n'
    yq '
.variants // {}
| ( .select = .select // [] )
| ( .select = select(.select | type == "!!seq").select // [.select] )
| ( .deselect = .deselect // [] )
| ( .deselect = select(.deselect | type == "!!seq").deselect // [.deselect] ) 
| (
    (.select | .[] | "+" + . ),
    (.deselect | .[] | "-" + . )
  )
' < "$1"
}

ports_document()
{
    if [ "$#" -eq 0 ]; then
	set -- "${macports_prefix}/etc/setup-macports.yaml"
    fi

    yq '
.ports // {} | .[] 
| ( .select = .select // [] )
| ( .select = select(.select | type == "!!seq").select // [.select] )
| ( .select = (.select | map("+" + . ) | join(" ")))
| ( .deselect = .deselect // [] )
| ( .deselect = select(.deselect | type == "!!seq").deselect // [.deselect] ) 
| ( .deselect = (.deselect | map("-" + . ) | join(" ")))
| ( [ .name, .select, .deselect ] | join (" "))
' < "$1"
}

sources_document()
{
    if [ "$#" -eq 0 ]; then
	set -- "${macports_prefix}/etc/setup-macports.yaml"
    fi

    yq '
.sources // ["rsync://rsync.macports.org/macports/release/tarballs/ports.tar"]
| ( .[0] = .[0] + " [default]")
| .[]
' < "$1"
}

write_variants()
{
    macports_install -d -m 755 "${macports_prefix}/etc/macports"
    macports_install -m 644 /dev/null "${macports_prefix}/etc/macports/variants.conf"
    variants_document "$1" > "${macports_prefix}/etc/macports/variants.conf"
}

write_sources()
{
    macports_install -d -m 755 "${macports_prefix}/etc/macports"
    macports_install -m 644 /dev/null "${macports_prefix}/etc/macports/sources.conf"
    sources_document "$1" > "${macports_prefix}/etc/macports/sources.conf"
}

make_package()
{
    local macos version

    case $# in
	0)
	    macos=$(probe_macos)
	    version=$(yq ".version // \"${macports_version}\"" < "${macports_prefix}/etc/setup-macports.yaml")
	    ;;
	1)
	    macos=$(probe_macos)
 	    version=$(yq ".version // \"${macports_version}\"" < "$1")
	    ;;
	2)
	    macos="$1"
	    version="$2"
	    ;;
    esac
    known_macos_db | awk -F'-' "-vmacos=${macos}" "-vversion=${version}" '
$2 == macos {
  printf("https://github.com/macports/macports-base/releases/download/v%s/MacPorts-%s-%s-%s.pkg", version, version, $1, $2)
}
'
}

macports_user()
{
    local conf
    conf="${macports_prefix}/etc/macports/macports.conf"
    if [ -r "${conf}" ]; then
	awk '$1 == "macportsuser" {user = $2} END {print(user ? user : "macports")}' "${conf}"
    else
	printf 'macports\n'
    fi
}

ensure_macports_user()
{
    local user uid gid
    user="${1:-$(macports_user)}"

    if ! dscl -q . -read "/Groups/${user}" > /dev/null 2>&1; then
	wlog 'Info' 'Creating group \047%s\047.' "${user}"
	sudo dseditgroup -q -o create "${user}"
    fi

    if ! dscl -q . -read "/Users/${user}" > /dev/null 2>&1; then
	wlog 'Info' 'Creating user \047%s\047.' "${user}"
	uid=501
	while [ -n "$(dscl -q /Search -search /Users UniqueID "${uid}")" ]; do
	    uid=$(expr "${uid}" + 1)
	done
	gid=$(dscl -q . -read "/Groups/${user}" PrimaryGroupID | awk '{print $2}')
	sudo dscl -q . -create "/Users/${user}" UniqueID "${uid}"
	sudo dscl -q . -create "/Users/${user}" RealName MacPorts
	sudo dscl -q . -create "/Users/${user}" Password '*'
	sudo dscl -q . -create "/Users/${user}" PrimaryGroupID "${gid}"
	sudo dscl -q . -create "/Users/${user}" NFSHomeDirectory "${macports_prefix}/var/macports/home"
	sudo dscl -q . -create "/Users/${user}" UserShell /usr/bin/false
	sudo dscl -q . -create "/Users/${user}" IsHidden 1
    fi
}

cache_key()
{
    local macos arch
    macos=$(probe_macos)
    arch=$(probe_architecture)
    shasum -a 256 < "${macports_prefix}/etc/setup-macports.yaml"\
	| awk -v "macos=${macos}" -v "arch=${arch}" '{print(macos "-" arch "-" $1)}'
}

# End of file `macports.sh'
