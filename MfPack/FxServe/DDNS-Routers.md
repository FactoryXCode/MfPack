# Routers with Integrated DDNS Support

## Overview

Dynamic DNS (DDNS) automatically associates a hostname with a changing public IP address. This is useful for hosting web servers, Internet radio stations, streaming services, FTP servers and VPN servers.

There are two principal implementations:

- **Manufacturer-provided DDNS:** The router includes a DDNS client and the manufacturer provides a hostname service.
- **External DDNS:** The router includes a DDNS client that updates a third-party provider, such as No-IP, DynDNS or DuckDNS, where supported.

## 1. Manufacturers offering DDNS services

| Manufacturer | Example router models | DDNS domain | Service |
| :--- | :--- | :--- | :--- |
| [ASUS](https://www.asus.com/) | RT-AX55, RT-AX82U, RT-AX86U, RT-AX92U, ZenWiFi AX | `*.asuscomm.com` | Free |
| [TP-Link](https://www.tp-link.com/) | Archer AX55, AX73, AXE75, BE900 | `*.tplinkdns.com` | Free |
| [AVM FRITZ!Box](https://fritz.com/) | 7530 AX, 7590 AX, 7690, 5590 Fiber, 5690 Pro | `*.myfritz.net` | Free |
| [Synology](https://www.synology.com/) | RT2600ac, MR2200ac, RT6600ax, WRX560 | `*.synology.me` | Free |
| [MikroTik](https://mikrotik.com/) | hAP ax², hAP ax³, RB5009, CCR2004 | `*.sn.mynetname.net` | Free |
| [Keenetic](https://keenetic.com/) | Hopper, Hero, Giga, Ultra | `*.keenetic.link` | Free |
| [DrayTek](https://www.draytek.com/) | Vigor 2865, 2866, 2927, 2962 | `*.drayddns.com` | Subject to licensing terms |
| [NETGEAR](https://www.netgear.com/) | Nighthawk R7000, RAX50, RAX70, RAX120 | `*.mynetgear.com` | Free tier via No-IP |
| [GL.iNet](https://www.gl-inet.com/) | Flint, Flint 2, Beryl AX, Slate AX | `*.glddns.com` | Free |
| [Teltonika Networks](https://teltonika-networks.com/) | RUT241, RUT956, RUTX11, RUTX50 | `*.rut.teltonika.lt` | On supported devices |

> [!NOTE]
> These are indicative model lists, not a verified compatibility matrix. Availability, hostname suffixes, account requirements and pricing may vary by firmware, hardware revision, region and service terms. Some services also offer remote-access or proxy functionality distinct from conventional DDNS.

## 2. Routers supporting external DDNS providers

| Manufacturer | Example router models | DDNS support |
| :--- | :--- | :--- |
| [Ubiquiti](https://ui.com/) | Dream Machine Pro, Dream Machine SE, Cloud Gateway Ultra | External providers |
| [Linksys](https://www.linksys.com/) | MR7350, MR9600, WRT3200ACM | DynDNS, No-IP; model dependent |
| [D-Link](https://www.dlink.com/) | DIR-X1860, DIR-X5460 | External providers |
| [Tenda](https://www.tendacn.com/) | AC10, AC23, RX9 Pro | External providers |
| [Zyxel](https://www.zyxel.com/) | USG FLEX series | External providers |
| [Cisco](https://www.cisco.com/) | RV340, RV345 (legacy) | External providers |
| [Peplink](https://www.peplink.com/) | Balance 20X, Balance 310X | External providers |
| [OpenWrt](https://openwrt.org/) | Various compatible routers | Configurable DDNS packages and custom update URLs |

## 3. Routers of interest for self-hosted servers

The following models are candidates for hosting services such as Caddy, Icecast and live audio/video streaming servers.

| Router | Wireless standard | Main advantage |
| :--- | :--- | :--- |
| ASUS RT-BE88U | Wi-Fi 7 | 10 Gbps connectivity |
| ASUS RT-AX88U Pro | Wi-Fi 6 | Dual 2.5 Gbps ports |
| Synology RT6600ax | Wi-Fi 6 | Advanced network management |
| MikroTik RB5009UG+S+IN | Wired | Advanced routing and firewall configuration |
| GL.iNet Flint 2 | Wi-Fi 6 | OpenWrt-based firmware |
| TP-Link Archer BE800 | Wi-Fi 7 | Multi-gigabit networking |
| FRITZ!Box 7690 | Wi-Fi 7 | Integrated DSL modem and MyFRITZ service |

### Recommended firmware capabilities

- Automatic DDNS updates without periodic manual confirmation.
- IPv4 (A) and IPv6 (AAAA) registration.
- NAT loopback (hairpin NAT).
- Configurable TCP and UDP port forwarding.
- Custom DDNS update URLs.
- VLAN support.
- WireGuard VPN support.
- WAN connection monitoring and automatic reconnection.
- DDNS updates following WAN failover.

## 4. ASUS DDNS considerations

ASUS provides integrated DDNS using the `asuscomm.com` domain. Supported routers may also allow an existing ASUS DDNS hostname to be transferred to a replacement ASUS router.

Check the official ASUS documentation for current firmware requirements, hostname transfer procedures and any changes to the DDNS infrastructure.

- [ASUS DDNS configuration and documentation](https://www.asus.com/global/support/faq/1011725/)
- [OpenWrt DDNS documentation](https://openwrt.org/docs/guide-user/services/ddns/client)

## 5. Public accessibility and CGNAT

> [!IMPORTANT]
> DDNS does not itself make a server accessible from the Internet. Conventional inbound IPv4 hosting requires a reachable public IPv4 address, appropriate port forwarding and firewall configuration. Carrier-grade NAT (CGNAT) may prevent inbound IPv4 connections even when DDNS updates successfully. Public IPv6 connectivity or a suitable tunnel may provide alternatives.

For a typical Caddy, Icecast and FxServe installation, expose only the required public ports, normally TCP 80 and 443 when Caddy or FxServe acts as the reverse proxy. Icecast's internal port 8000 need not be publicly exposed in that configuration.

---

*This overview is non-exhaustive. Verify model-specific DDNS support and current service terms with the manufacturer before purchasing or deploying a router.  
Individual model specifications and service terms have not been independently verified for this document.*  

Copyright (c) FactoryX, all rights reserved.  
  
