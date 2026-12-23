#!/usr/bin/env bash
# Install the output policy in pasta's network namespace, then run bwrap.
set -euo pipefail

if [ "$#" -lt 3 ] || [ "$2" != -- ]; then
    echo 'usage: sandbox-network.sh <loopback|lan|public> -- <command> [args...]' >&2
    exit 2
fi
mode=$1
shift 2
case "$mode" in
    loopback|lan|public)
        ;;
    *)
        printf 'sandbox-network.sh: invalid network policy "%s"\n' "$mode" >&2
        exit 1
        ;;
esac
if ! command -v nft >/dev/null 2>&1; then
    printf 'sandbox-network.sh: network policy %s requires nft\n' "$mode" >&2
    exit 1
fi

valid_ipv4() {
    local address=$1
    local octet
    local -a octets
    [[ $address =~ ^([0-9]{1,3}\.){3}[0-9]{1,3}$ ]] || return 1
    IFS=. read -r -a octets <<< "$address"
    for octet in "${octets[@]}"; do
        if ((10#$octet > 255)); then
            return 1
        fi
    done
}

add_rule() {
    nft add rule inet filter output "$@"
}

is_private_or_loopback_ipv4() {
    local address=$1
    case "$address" in
        127.*|10.*|192.168.*)
            return 0
            ;;
        172.1[6-9].*|172.2[0-9].*|172.3[01].*)
            return 0
            ;;
        *)
            return 1
            ;;
    esac
}

add_dns_rules() {
    local nameserver
    for nameserver in "${nameservers[@]}"; do
        if [ "$mode" = lan ] && ! is_private_or_loopback_ipv4 "$nameserver"; then
            continue
        fi
        add_rule ip daddr "$nameserver" udp dport 53 accept
        add_rule ip daddr "$nameserver" tcp dport 53 accept
    done
}

nameservers=()
resolv_conf=${BOILERPLATE_SANDBOX_RESOLV_CONF:-/etc/resolv.conf}
if [ "$mode" = lan ] || [ "$mode" = public ]; then
    if [ ! -r "$resolv_conf" ]; then
        printf 'sandbox-network.sh: cannot read %s for DNS policy\n' "$resolv_conf" >&2
        exit 1
    fi
    while IFS= read -r line || [ -n "$line" ]; do
        if [[ $line =~ ^[[:space:]]*nameserver[[:space:]]+([^[:space:]]+) ]]; then
            candidate=${BASH_REMATCH[1]}
            # IPv6 and malformed entries never become nft rule arguments.
            if valid_ipv4 "$candidate"; then
                nameservers+=("$candidate")
            fi
        fi
    done < "$resolv_conf"
fi

nft add table inet filter
nft add chain inet filter output '{ type filter hook output priority 0; policy drop; }'

# Link-local metadata is never an allowed DNS or LAN destination.
add_rule ip daddr 169.254.0.0/16 drop
add_rule oifname "lo" accept
add_rule ip daddr 127.0.0.0/8 accept

case "$mode" in
    loopback)
        ;;
    lan)
        add_rule ip daddr 10.0.0.0/8 accept
        add_rule ip daddr 172.16.0.0/12 accept
        add_rule ip daddr 192.168.0.0/16 accept
        add_dns_rules
        ;;
    public)
        # DNS is an explicit exception: configured IPv4 nameservers on port 53
        # are accepted even when they are private, before the non-public drops.
        add_dns_rules
        add_rule ip daddr 0.0.0.0/8 drop
        add_rule ip daddr 10.0.0.0/8 drop
        add_rule ip daddr 100.64.0.0/10 drop
        add_rule ip daddr 172.16.0.0/12 drop
        add_rule ip daddr 192.0.0.0/24 drop
        add_rule ip daddr 192.0.2.0/24 drop
        add_rule ip daddr 192.12.109.0/24 drop
        add_rule ip daddr 192.31.196.0/24 drop
        add_rule ip daddr 192.52.193.0/24 drop
        add_rule ip daddr 192.88.99.0/24 drop
        add_rule ip daddr 192.168.0.0/16 drop
        add_rule ip daddr 192.175.48.0/24 drop
        add_rule ip daddr 198.18.0.0/15 drop
        add_rule ip daddr 198.51.100.0/24 drop
        add_rule ip daddr 203.0.113.0/24 drop
        add_rule ip daddr 224.0.0.0/4 drop
        add_rule ip daddr 240.0.0.0/4 drop
        add_rule ip daddr 0.0.0.0/0 accept
        ;;
esac

exec "$@"
