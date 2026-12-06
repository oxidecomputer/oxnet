// Copyright 2025 Oxide Computer Company

use std::{
    cmp::Ordering,
    net::{AddrParseError, IpAddr, Ipv4Addr, Ipv6Addr},
    num::ParseIntError,
};

#[cfg(feature = "ula")]
use {
    rand::RngExt,
    std::time::{SystemTime, SystemTimeError},
};

/// A prefix error during the creation of an [IpNet], [Ipv4Net], or [Ipv6Net]
#[derive(Debug, Clone, PartialEq)]
pub struct IpNetPrefixError(u8);

impl std::fmt::Display for IpNetPrefixError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "invalid network prefix {}", self.0)
    }
}
impl std::error::Error for IpNetPrefixError {}

/// An error during the parsing of an [IpNet], [Ipv4Net], or [Ipv6Net]
#[derive(Debug, Clone)]
pub enum IpNetParseError {
    /// Failure to parse the address
    InvalidAddr(AddrParseError),
    /// Bad prefix value
    PrefixValue(IpNetPrefixError),
    /// No slash to indicate the prefix
    NoPrefix,
    /// Prefix parse error
    InvalidPrefix(ParseIntError),
}

impl std::fmt::Display for IpNetParseError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            IpNetParseError::InvalidAddr(e) => e.fmt(f),
            IpNetParseError::PrefixValue(e) => {
                write!(f, "invalid prefix value: {e}")
            }
            IpNetParseError::NoPrefix => write!(f, "missing '/' character"),
            IpNetParseError::InvalidPrefix(e) => e.fmt(f),
        }
    }
}
impl std::error::Error for IpNetParseError {}

/// A subnet, either IPv4 or IPv6
#[cfg_attr(feature = "serde", derive(serde::Deserialize, serde::Serialize))]
#[cfg_attr(feature = "serde", serde(untagged))]
#[derive(Clone, Copy, Debug, Hash, PartialEq, Eq, PartialOrd, Ord)]
pub enum IpNet {
    /// An IPv4 subnet
    V4(Ipv4Net),
    /// An IPv6 subnet
    V6(Ipv6Net),
}

impl IpNet {
    /// Create an IpNet with the given address and prefix width.
    pub fn new(addr: IpAddr, prefix: u8) -> Result<Self, IpNetPrefixError> {
        match addr {
            IpAddr::V4(addr) => Ok(Self::V4(Ipv4Net::new(addr, prefix)?)),
            IpAddr::V6(addr) => Ok(Self::V6(Ipv6Net::new(addr, prefix)?)),
        }
    }

    /// Create an IpNet with the given address and prefix width with no checks
    /// for the validity of the prefix length.
    pub const fn new_unchecked(addr: IpAddr, prefix: u8) -> Self {
        match addr {
            IpAddr::V4(addr) => Self::V4(Ipv4Net::new_unchecked(addr, prefix)),
            IpAddr::V6(addr) => Self::V6(Ipv6Net::new_unchecked(addr, prefix)),
        }
    }

    /// Create an IpNet that contains *exclusively* the given address.
    pub fn host_net(addr: IpAddr) -> Self {
        match addr {
            IpAddr::V4(addr) => Self::V4(Ipv4Net::host_net(addr)),
            IpAddr::V6(addr) => Self::V6(Ipv6Net::host_net(addr)),
        }
    }

    /// Return the base address.
    pub const fn addr(&self) -> IpAddr {
        match self {
            IpNet::V4(inner) => IpAddr::V4(inner.addr()),
            IpNet::V6(inner) => IpAddr::V6(inner.addr()),
        }
    }

    /// Return the prefix address (the base address with the mask applied).
    pub fn prefix(&self) -> IpAddr {
        match self {
            IpNet::V4(inner) => inner.prefix().into(),
            IpNet::V6(inner) => inner.prefix().into(),
        }
    }

    /// Return this net with the host bits cleared.
    #[must_use]
    pub fn clear_host(&self) -> Self {
        match self {
            IpNet::V4(inner) => inner.clear_host().into(),
            IpNet::V6(inner) => inner.clear_host().into(),
        }
    }

    /// Return the prefix length.
    pub const fn width(&self) -> u8 {
        match self {
            IpNet::V4(inner) => inner.width(),
            IpNet::V6(inner) => inner.width(),
        }
    }

    /// Return the netmask address derived from prefix length.
    pub fn mask_addr(&self) -> IpAddr {
        match self {
            IpNet::V4(inner) => inner.mask_addr().into(),
            IpNet::V6(inner) => inner.mask_addr().into(),
        }
    }

    /// Return `true` iff the subnet contains only the base address i.e. the
    /// size is exactly one address.
    pub const fn is_host_net(&self) -> bool {
        match self {
            IpNet::V4(inner) => inner.is_host_net(),
            IpNet::V6(inner) => inner.is_host_net(),
        }
    }

    /// Return `true` iff the base address corresponds to the all-zeroes host
    /// ID in the subnet.
    pub fn is_network_address(&self) -> bool {
        match self {
            IpNet::V4(inner) => inner.is_network_address(),
            IpNet::V6(inner) => inner.is_network_address(),
        }
    }

    /// Return `true` iff this subnet is in a multicast address range.
    pub const fn is_multicast(&self) -> bool {
        match self {
            IpNet::V4(inner) => inner.is_multicast(),
            IpNet::V6(inner) => inner.is_multicast(),
        }
    }

    /// Return `true` iff this subnet is in an administratively scoped
    /// multicast address range with boundaries that are administratively
    /// configured.
    ///
    /// "Admin" is short for "administratively"; these scopes have boundaries
    /// configured by network administrators, unlike well-known scopes like
    /// link-local or global.
    ///
    /// For IPv4, this is 239.0.0.0/8 as defined in [RFC 2365] and [RFC 5771].
    /// For IPv6, this includes scopes 4, 5, and 8 (admin-local, site-local,
    /// organization-local) as defined in [RFC 7346] and [RFC 4291].
    ///
    /// [RFC 2365]: https://tools.ietf.org/html/rfc2365
    /// [RFC 5771]: https://tools.ietf.org/html/rfc5771
    /// [RFC 7346]: https://tools.ietf.org/html/rfc7346
    /// [RFC 4291]: https://tools.ietf.org/html/rfc4291
    pub const fn is_admin_scoped_multicast(&self) -> bool {
        match self {
            IpNet::V4(inner) => inner.is_admin_scoped_multicast(),
            IpNet::V6(inner) => inner.is_admin_scoped_multicast(),
        }
    }

    /// Return `true` iff this subnet is in an admin-local multicast address
    /// range (scope 4) as defined in [RFC 7346] and [RFC 4291].
    /// This is only defined for IPv6. IPv4 does not have an equivalent
    /// "admin-local" scope.
    ///
    /// [RFC 7346]: https://tools.ietf.org/html/rfc7346
    /// [RFC 4291]: https://tools.ietf.org/html/rfc4291
    pub const fn is_admin_local_multicast(&self) -> bool {
        match self {
            IpNet::V4(_inner) => false,
            IpNet::V6(inner) => inner.is_admin_local_multicast(),
        }
    }

    /// Return `true` iff this subnet is in a local multicast address range.
    /// For IPv4, this is 239.255.0.0/16 (IPv4 Local Scope) as defined in
    /// [RFC 2365]. IPv6 does not have an equivalent "local" scope.
    ///
    /// [RFC 2365]: https://tools.ietf.org/html/rfc2365
    pub const fn is_local_multicast(&self) -> bool {
        match self {
            IpNet::V4(inner) => inner.is_local_multicast(),
            IpNet::V6(_inner) => false,
        }
    }

    /// Return `true` iff this subnet is in a site-local multicast address
    /// range. This is only defined for IPv6 (scope 5) as defined in [RFC 7346]
    /// and [RFC 4291]. IPv4 does not have a site-local multicast scope.
    ///
    /// [RFC 7346]: https://tools.ietf.org/html/rfc7346
    /// [RFC 4291]: https://tools.ietf.org/html/rfc4291
    pub const fn is_site_local_multicast(&self) -> bool {
        match self {
            IpNet::V4(_inner) => false,
            IpNet::V6(inner) => inner.is_site_local_multicast(),
        }
    }

    /// Return `true` iff this subnet is in an organization-local multicast
    /// address range.
    ///
    /// For IPv4, this is 239.192.0.0/14 as defined in [RFC 2365].
    /// For IPv6, this is scope 8 as defined in [RFC 7346] and [RFC 4291].
    ///
    /// [RFC 2365]: https://tools.ietf.org/html/rfc2365
    /// [RFC 7346]: https://tools.ietf.org/html/rfc7346
    /// [RFC 4291]: https://tools.ietf.org/html/rfc4291
    pub const fn is_org_local_multicast(&self) -> bool {
        match self {
            IpNet::V4(inner) => inner.is_org_local_multicast(),
            IpNet::V6(inner) => inner.is_org_local_multicast(),
        }
    }

    /// Return `true` iff this subnet is in a Unique Local Address range.
    /// This is only valid for IPv6 addresses.
    pub const fn is_unique_local(&self) -> bool {
        match self {
            IpNet::V4(_inner) => false, // IPv4 does not support ULA
            IpNet::V6(inner) => inner.is_unique_local(),
        }
    }

    /// Return `true` iff this subnet is in a loopback address range.
    pub const fn is_loopback(&self) -> bool {
        match self {
            IpNet::V4(inner) => inner.is_loopback(),
            IpNet::V6(inner) => inner.is_loopback(),
        }
    }

    /// Return `true` if the provided address is contained in self.
    ///
    /// This returns `false` if the address and the network are of different IP
    /// families.
    pub fn contains(&self, addr: IpAddr) -> bool {
        match (self, addr) {
            (IpNet::V4(net), IpAddr::V4(ip)) => net.contains(ip),
            (IpNet::V6(net), IpAddr::V6(ip)) => net.contains(ip),
            (_, _) => false,
        }
    }

    /// Returns `true` iff this subnet is wholly contained within `other`.
    ///
    /// This returns `false` if the address and the network are of different IP
    /// families.
    pub fn is_subnet_of(&self, other: &Self) -> bool {
        match (self, other) {
            (IpNet::V4(net), IpNet::V4(other)) => net.is_subnet_of(other),
            (IpNet::V6(net), IpNet::V6(other)) => net.is_subnet_of(other),
            (_, _) => false,
        }
    }

    /// Returns `true` iff `other` is wholly contained within this subnet.
    ///
    /// This returns `false` if the address and the network are of different IP
    /// families.
    pub fn is_supernet_of(&self, other: &Self) -> bool {
        other.is_subnet_of(self)
    }

    /// Return `true` if the provided `IpNet` shares any IP addresses with
    /// `self` (e.g., `self.is_subnet_of(other)`, or vice-versa).
    ///
    /// This returns `false` if the networks are of different IP families.
    pub fn overlaps(&self, other: &Self) -> bool {
        match (self, other) {
            (IpNet::V4(net), IpNet::V4(other)) => net.overlaps(other),
            (IpNet::V6(net), IpNet::V6(other)) => net.overlaps(other),
            (_, _) => false,
        }
    }

    /// Return `true` if this is an IPv4 network.
    pub const fn is_ipv4(&self) -> bool {
        matches!(self, IpNet::V4(_))
    }

    /// Return `true` if this is an IPv6 network.
    pub const fn is_ipv6(&self) -> bool {
        matches!(self, IpNet::V6(_))
    }
}

impl From<Ipv4Net> for IpNet {
    fn from(n: Ipv4Net) -> IpNet {
        IpNet::V4(n)
    }
}

impl From<Ipv6Net> for IpNet {
    fn from(n: Ipv6Net) -> IpNet {
        IpNet::V6(n)
    }
}

impl std::fmt::Display for IpNet {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            IpNet::V4(inner) => write!(f, "{inner}"),
            IpNet::V6(inner) => write!(f, "{inner}"),
        }
    }
}

impl std::str::FromStr for IpNet {
    type Err = IpNetParseError;

    fn from_str(s: &str) -> Result<Self, Self::Err> {
        let Some((addr_str, prefix_str)) = s.split_once('/') else {
            return Err(IpNetParseError::NoPrefix);
        };

        let prefix = prefix_str.parse().map_err(IpNetParseError::InvalidPrefix)?;
        let addr = addr_str.parse().map_err(IpNetParseError::InvalidAddr)?;
        IpNet::new(addr, prefix).map_err(IpNetParseError::PrefixValue)
    }
}

#[cfg(feature = "schemars")]
impl schemars::JsonSchema for IpNet {
    fn schema_name() -> String {
        "IpNet".to_string()
    }

    fn json_schema(gen: &mut schemars::gen::SchemaGenerator) -> schemars::schema::Schema {
        use crate::schema_util::label_schema;
        schemars::schema::SchemaObject {
            subschemas: Some(Box::new(schemars::schema::SubschemaValidation {
                one_of: Some(vec![
                    label_schema("v4", gen.subschema_for::<Ipv4Net>()),
                    label_schema("v6", gen.subschema_for::<Ipv6Net>()),
                ]),
                ..Default::default()
            })),
            extensions: crate::schema_util::extension("IpNet", "0.1.0"),
            ..Default::default()
        }
        .into()
    }
}

/// The maximum width of an IPv4 subnet
pub const IPV4_NET_WIDTH_MAX: u8 = 32;

/// An IPv4 subnet
#[derive(Clone, Copy, Debug, Hash, PartialEq, Eq, PartialOrd, Ord)]
pub struct Ipv4Net {
    addr: Ipv4Addr,
    width: u8,
}

impl Ipv4Net {
    /// Create an Ipv4Net with the given address and prefix width.
    pub fn new(addr: Ipv4Addr, width: u8) -> Result<Self, IpNetPrefixError> {
        if width > IPV4_NET_WIDTH_MAX {
            Err(IpNetPrefixError(width))
        } else {
            Ok(Self { addr, width })
        }
    }

    /// Create an Ipv4Net with the given address and prefix width with no
    /// checks for the validity of the prefix length.
    pub const fn new_unchecked(addr: Ipv4Addr, width: u8) -> Self {
        Self { addr, width }
    }

    /// Create an Ipv4Net that contains *exclusively* the given address.
    pub const fn host_net(addr: Ipv4Addr) -> Self {
        Self {
            addr,
            width: IPV4_NET_WIDTH_MAX,
        }
    }

    /// Return the base address used to create this subnet.
    pub const fn addr(&self) -> Ipv4Addr {
        self.addr
    }

    /// Return the prefix width.
    pub const fn width(&self) -> u8 {
        self.width
    }

    pub(crate) fn mask(&self) -> u32 {
        Self::mask_for_width(self.width)
    }

    pub(crate) fn mask_for_width(width: u8) -> u32 {
        u32::MAX
            .checked_shl((IPV4_NET_WIDTH_MAX - width) as u32)
            .unwrap_or(0)
    }

    /// Return the netmask address derived from prefix length.
    pub fn mask_addr(&self) -> Ipv4Addr {
        Ipv4Addr::from(self.mask())
    }

    /// Return true iff the subnet contains only the base address i.e. the
    /// size is exactly one address.
    pub const fn is_host_net(&self) -> bool {
        self.width == IPV4_NET_WIDTH_MAX
    }

    /// Return `true` iff the base address corresponds to the all-zeroes host
    /// ID in the subnet.
    pub fn is_network_address(&self) -> bool {
        self.addr == self.prefix()
    }

    /// Return `true` iff this subnet is in a multicast address range.
    pub const fn is_multicast(&self) -> bool {
        self.addr.is_multicast()
    }

    /// Return `true` iff this subnet is in an administratively scoped multicast
    /// address range (239.0.0.0/8) as defined in [RFC 2365] and [RFC 5771].
    ///
    /// "Admin" is short for "administratively"; these scopes have boundaries
    /// configured by network administrators.
    ///
    /// [RFC 2365]: https://tools.ietf.org/html/rfc2365
    /// [RFC 5771]: https://tools.ietf.org/html/rfc5771
    pub const fn is_admin_scoped_multicast(&self) -> bool {
        // RFC 2365/RFC 5771, §10: The administratively scoped IPv4 multicast
        // space is 239/8
        // IPv4 multicast is 224.0.0.0/4, so 239/8 is a subset of that
        self.addr.octets()[0] == 239
    }

    /// Return `true` iff this subnet is in a local multicast address range
    /// (239.255.0.0/16) as defined in [RFC 2365]. This is the IPv4 Local
    /// Scope.
    ///
    /// [RFC 2365]: https://tools.ietf.org/html/rfc2365
    pub const fn is_local_multicast(&self) -> bool {
        // RFC 2365: 239.255.0.0/16 is defined to be the IPv4 Local Scope
        let octets = self.addr.octets();
        octets[0] == 239 && octets[1] == 255
    }

    /// Return `true` iff this subnet is in an organization-local multicast
    /// address range (239.192.0.0/14) as defined in [RFC 2365].
    ///
    /// [RFC 2365]: https://tools.ietf.org/html/rfc2365
    pub const fn is_org_local_multicast(&self) -> bool {
        // RFC 2365: The IPv4 Organization Local Scope is 239.192.0.0/14
        // This is 239.192.0.0 - 239.195.255.255
        let octets = self.addr.octets();
        octets[0] == 239 && (octets[1] >= 192 && octets[1] <= 195)
    }

    /// Return `true` iff this subnet is in a loopback address range.
    pub const fn is_loopback(&self) -> bool {
        self.addr.is_loopback()
    }

    /// Return the number of addresses contained within this subnet or None for
    /// a /0 subnet whose value would be one larger than can be represented in
    /// a `u32`.
    pub const fn size(&self) -> Option<u32> {
        1u32.checked_shl((IPV4_NET_WIDTH_MAX - self.width) as u32)
    }

    /// Return the prefix address (the base address with the mask applied).
    pub fn prefix(&self) -> Ipv4Addr {
        self.first_addr()
    }

    /// Return this net with the host bits cleared.
    #[must_use]
    pub fn clear_host(&self) -> Ipv4Net {
        Self::new_unchecked(self.prefix(), self.width)
    }

    /// Return the network address for subnets as applicable; /31 and /32
    /// subnets return `None`.
    pub fn network(&self) -> Option<Ipv4Addr> {
        (self.width < 31).then(|| self.first_addr())
    }

    /// Return the broadcast address for subnets as applicable; /31 and /32
    /// subnets return `None`.
    pub fn broadcast(&self) -> Option<Ipv4Addr> {
        (self.width < 31).then(|| self.last_addr())
    }

    /// Return the first address within this subnet.
    pub fn first_addr(&self) -> Ipv4Addr {
        let addr: u32 = self.addr.into();
        Ipv4Addr::from(addr & self.mask())
    }

    /// Return the last address within this subnet.
    pub fn last_addr(&self) -> Ipv4Addr {
        let addr: u32 = self.addr.into();
        Ipv4Addr::from(addr | !self.mask())
    }

    /// Return the first host address within this subnet. For /31 and /32
    /// subnets that is the first address; for wider subnets this returns
    /// the address immediately after the network address.
    pub fn first_host(&self) -> Ipv4Addr {
        let mask = self.mask();
        let addr: u32 = self.addr.into();
        let first = addr & mask;
        if self.width == 31 || self.width == 32 {
            Ipv4Addr::from(first)
        } else {
            Ipv4Addr::from(first + 1)
        }
    }

    /// Return the last host address within this subnet. For /31 and /32
    /// subnets that is the last address (there is no broadcast address); for
    /// wider subnets this returns the address immediately before the broadcast
    /// address.
    pub fn last_host(&self) -> Ipv4Addr {
        let mask = self.mask();
        let addr: u32 = self.addr.into();
        let last = addr | !mask;
        if self.width == 31 || self.width == 32 {
            Ipv4Addr::from(last)
        } else {
            Ipv4Addr::from(last - 1)
        }
    }

    /// Return `true` iff the given IP address is within the subnet.
    pub fn contains(&self, other: Ipv4Addr) -> bool {
        let mask = self.mask();
        let addr: u32 = self.addr.into();
        let other: u32 = other.into();

        (addr & mask) == (other & mask)
    }

    /// Return the nth address within this subnet or none if `n` is larger than
    /// the size of the subnet.
    pub fn nth(&self, n: usize) -> Option<Ipv4Addr> {
        let addr: u32 = self.addr.into();
        let nth = addr.checked_add(n.try_into().ok()?)?;
        (nth <= self.last_addr().into()).then_some(nth.into())
    }

    /// Produce an iterator over all addresses within this subnet.
    pub fn addr_iter(&self) -> impl Iterator<Item = Ipv4Addr> {
        Ipv4NetIter {
            next: Some(self.first_addr().into()),
            last: self.last_addr().into(),
        }
    }

    /// Produce an iterator over all hosts within this subnet. For /31 and /32
    /// subnets, this is all addresses; for all larger subnets this excludes
    /// the first (network) and last (broadcast) addresses.
    pub fn host_iter(&self) -> impl Iterator<Item = Ipv4Addr> {
        Ipv4NetIter {
            next: Some(self.first_host().into()),
            last: self.last_host().into(),
        }
    }

    /// Returns `true` iff this subnet is wholly contained within `other`.
    pub fn is_subnet_of(&self, other: &Self) -> bool {
        other.first_addr() <= self.first_addr() && other.last_addr() >= self.last_addr()
    }

    /// Returns `true` iff `other` is wholly contained within this subnet.
    pub fn is_supernet_of(&self, other: &Self) -> bool {
        other.is_subnet_of(self)
    }

    /// Return `true` if the `other` shares any IP addresses with `self`
    /// (e.g., `self.is_subnet_of(other)`, or vice-versa).
    pub fn overlaps(&self, other: &Self) -> bool {
        let (parent, child) = if self.width <= other.width {
            (self, other)
        } else {
            (other, self)
        };

        child.is_subnet_of(parent)
    }

    /// Resize this subnet.
    ///
    /// If the new width is less than the current width the underlying address
    /// is truncated to the new width.
    ///
    /// If the new width is greater than the current width the underlying
    /// address is extended with the `fill` bits. The `fill` value is shifted
    /// so first byte of the fill is used for the first byte of the extended
    /// subnet. After shifting, the fill is truncated to not extend beyond the
    /// new width. The `fill` is applied as a logical or. If the source prefix
    /// has non-zero values in host bits and `fill` is non-zero, the result
    /// will be the logical or of the `fill` with the host bits.
    ///
    /// # Examples
    ///
    /// Basic usage:
    /// ```
    /// # use oxnet::Ipv4Net;
    /// let s16: Ipv4Net = "10.1.0.0/16".parse().unwrap();
    /// // Extend to /24 by adding 0x02 in the third octet
    /// let s24 = s16.resize(24, 2).unwrap();
    /// assert_eq!(s24.to_string(), "10.1.2.0/24");
    /// ```
    ///
    /// Non-zero values in host-bits:
    /// ```
    /// # use oxnet::Ipv4Net;
    /// let s16: Ipv4Net = "10.1.2.3/16".parse().unwrap();
    /// let s24 = s16.resize(24, 0).unwrap();
    /// assert_eq!(s24, "10.1.2.3/24".parse().unwrap());
    /// let s24 = s16.resize(24, 255).unwrap();
    /// assert_eq!(s24, "10.1.255.3/24".parse().unwrap());
    /// ```
    pub fn resize(&self, width: u8, fill: u32) -> Result<Self, IpNetPrefixError> {
        if width > IPV4_NET_WIDTH_MAX {
            return Err(IpNetPrefixError(width));
        }
        match width.cmp(&self.width) {
            Ordering::Less => Ok(Self {
                addr: Ipv4Addr::from(u32::from(self.addr) & Self::mask_for_width(width)),
                width,
            }),
            Ordering::Equal => Ok(*self),
            Ordering::Greater => {
                let fill = (fill << (IPV4_NET_WIDTH_MAX - width)) & Self::mask_for_width(width);
                Ok(Self {
                    addr: Ipv4Addr::from(u32::from(self.addr) | fill),
                    width,
                })
            }
        }
    }
}

impl std::fmt::Display for Ipv4Net {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{}/{}", self.addr, self.width)
    }
}

impl std::str::FromStr for Ipv4Net {
    type Err = IpNetParseError;

    fn from_str(s: &str) -> Result<Self, Self::Err> {
        let Some((addr_str, prefix_str)) = s.split_once('/') else {
            return Err(IpNetParseError::NoPrefix);
        };

        let prefix = prefix_str.parse().map_err(IpNetParseError::InvalidPrefix)?;
        let addr = addr_str.parse().map_err(IpNetParseError::InvalidAddr)?;
        Ipv4Net::new(addr, prefix).map_err(IpNetParseError::PrefixValue)
    }
}

#[cfg(feature = "serde")]
impl<'de> serde::Deserialize<'de> for Ipv4Net {
    fn deserialize<D>(deserializer: D) -> Result<Self, D::Error>
    where
        D: serde::Deserializer<'de>,
    {
        String::deserialize(deserializer)?
            .parse()
            .map_err(<D::Error as serde::de::Error>::custom)
    }
}

#[cfg(feature = "serde")]
impl serde::Serialize for Ipv4Net {
    fn serialize<S>(&self, serializer: S) -> Result<S::Ok, S::Error>
    where
        S: serde::Serializer,
    {
        serializer.serialize_str(&format!("{self}"))
    }
}

#[cfg(feature = "schemars")]
const IPV4_NET_REGEX: &str = concat!(
    r#"^(([0-9]|[1-9][0-9]|1[0-9][0-9]|2[0-4][0-9]|25[0-5])\.){3}"#,
    r#"([0-9]|[1-9][0-9]|1[0-9][0-9]|2[0-4][0-9]|25[0-5])"#,
    r#"/([0-9]|1[0-9]|2[0-9]|3[0-2])$"#,
);

#[cfg(feature = "schemars")]
impl schemars::JsonSchema for Ipv4Net {
    fn schema_name() -> String {
        "Ipv4Net".to_string()
    }

    fn json_schema(_: &mut schemars::gen::SchemaGenerator) -> schemars::schema::Schema {
        schemars::schema::SchemaObject {
            metadata: Some(Box::new(schemars::schema::Metadata {
                title: Some("An IPv4 subnet".to_string()),
                description: Some("An IPv4 subnet, including prefix and prefix length".to_string()),
                examples: vec!["192.168.1.0/24".into()],
                ..Default::default()
            })),
            instance_type: Some(schemars::schema::InstanceType::String.into()),
            string: Some(Box::new(schemars::schema::StringValidation {
                pattern: Some(IPV4_NET_REGEX.to_string()),
                ..Default::default()
            })),
            extensions: crate::schema_util::extension("Ipv4Net", "0.1.0"),
            ..Default::default()
        }
        .into()
    }
}

/// The highest value for an IPv6 subnet prefix
pub const IPV6_NET_WIDTH_MAX: u8 = 128;

/// IPv6 multicast scope values as defined in [RFC 4291] and [RFC 7346].
///
/// [RFC 4291]: https://tools.ietf.org/html/rfc4291
/// [RFC 7346]: https://tools.ietf.org/html/rfc7346
#[derive(Clone, Copy, Debug, Hash, PartialEq, Eq, PartialOrd, Ord)]
#[cfg_attr(feature = "serde", derive(serde::Deserialize, serde::Serialize))]
pub enum MulticastScopeV6 {
    /// Interface-local scope (0x1)
    InterfaceLocal = 0x1,
    /// Link-local scope (0x2)
    LinkLocal = 0x2,
    /// Admin-local scope (0x4) - administratively configured
    AdminLocal = 0x4,
    /// Site-local scope (0x5) - administratively configured
    SiteLocal = 0x5,
    /// Organization-local scope (0x8) - administratively configured
    OrganizationLocal = 0x8,
    /// Global scope (0xE)
    Global = 0xE,
}

impl MulticastScopeV6 {
    /// Returns `true` if this scope is administratively configured
    /// (scopes 4, 5, 8).
    pub const fn is_admin_scoped_multicast(&self) -> bool {
        matches!(
            self,
            MulticastScopeV6::AdminLocal
                | MulticastScopeV6::SiteLocal
                | MulticastScopeV6::OrganizationLocal
        )
    }

    /// Create a `MulticastScopeV6` from a raw scope value.
    /// Returns `None` if the scope value is not recognized.
    pub const fn from_u8(scope: u8) -> Option<Self> {
        match scope {
            0x1 => Some(MulticastScopeV6::InterfaceLocal),
            0x2 => Some(MulticastScopeV6::LinkLocal),
            0x4 => Some(MulticastScopeV6::AdminLocal),
            0x5 => Some(MulticastScopeV6::SiteLocal),
            0x8 => Some(MulticastScopeV6::OrganizationLocal),
            0xE => Some(MulticastScopeV6::Global),
            _ => None,
        }
    }
}

/// An IPv6 subnet
#[derive(Clone, Copy, Debug, Hash, PartialEq, Eq, PartialOrd, Ord)]
pub struct Ipv6Net {
    addr: Ipv6Addr,
    width: u8,
}

impl Ipv6Net {
    /// Create an Ipv6Net with the given base address and prefix width.
    pub fn new(addr: Ipv6Addr, width: u8) -> Result<Self, IpNetPrefixError> {
        if width > IPV6_NET_WIDTH_MAX {
            Err(IpNetPrefixError(width))
        } else {
            Ok(Self { addr, width })
        }
    }

    /// Create an Ipv6Net with the given address and prefix width with no
    /// checks for the validity of the prefix length.
    pub const fn new_unchecked(addr: Ipv6Addr, width: u8) -> Self {
        Self { addr, width }
    }

    /// Create an Ipv6Net that contains *exclusively* the given address.
    pub const fn host_net(addr: Ipv6Addr) -> Self {
        Self {
            addr,
            width: IPV6_NET_WIDTH_MAX,
        }
    }

    /// Return the base address used to create this subnet.
    pub const fn addr(&self) -> Ipv6Addr {
        self.addr
    }

    /// Return the prefix width.
    pub const fn width(&self) -> u8 {
        self.width
    }

    pub(crate) fn mask(&self) -> u128 {
        Self::mask_for_width(self.width)
    }

    pub(crate) fn mask_for_width(width: u8) -> u128 {
        u128::MAX
            .checked_shl((IPV6_NET_WIDTH_MAX - width) as u32)
            .unwrap_or(0)
    }

    /// Return the netmask address derived from prefix length.
    pub fn mask_addr(&self) -> Ipv6Addr {
        Ipv6Addr::from(self.mask())
    }

    /// Return true iff the subnet contains only the base address i.e. the
    /// size is exactly one address.
    pub const fn is_host_net(&self) -> bool {
        self.width == IPV6_NET_WIDTH_MAX
    }

    /// Return `true` iff the base address corresponds to the all-zeroes host
    /// ID in the subnet.
    pub fn is_network_address(&self) -> bool {
        self.addr == self.prefix()
    }

    /// Return `true` iff this subnet is in a multicast address range.
    pub const fn is_multicast(&self) -> bool {
        self.addr.is_multicast()
    }

    /// Return the IPv6 multicast scope if this subnet is a multicast address,
    /// or `None` otherwise. This extracts the scope field from the multicast
    /// address as defined in [RFC 4291] and [RFC 7346].
    ///
    /// [RFC 4291]: https://tools.ietf.org/html/rfc4291
    /// [RFC 7346]: https://tools.ietf.org/html/rfc7346
    pub const fn multicast_scope(&self) -> Option<MulticastScopeV6> {
        if !self.addr.is_multicast() {
            return None;
        }

        // Extract the scope field (bits 4-7 of the second byte)
        let segments = self.addr.segments();
        let scope = (segments[0] & 0x000F) as u8;

        MulticastScopeV6::from_u8(scope)
    }

    /// Return `true` iff this subnet is in an administratively scoped
    /// multicast address range with boundaries that are administratively
    /// configured.
    ///
    /// "Admin" is short for "administratively"; these scopes have boundaries
    /// configured by network administrators, unlike well-known scopes like
    /// link-local or global.
    ///
    /// For IPv6, this includes scopes 4, 5, and 8 (admin-local, site-local,
    /// organization-local) as defined in [RFC 7346] and [RFC 4291].
    ///
    /// [RFC 7346]: https://tools.ietf.org/html/rfc7346
    /// [RFC 4291]: https://tools.ietf.org/html/rfc4291
    pub const fn is_admin_scoped_multicast(&self) -> bool {
        match self.multicast_scope() {
            Some(scope) => scope.is_admin_scoped_multicast(),
            None => false,
        }
    }

    /// Return `true` iff this address is an admin-local multicast address
    /// (scope 4) as defined in [RFC 7346] and [RFC 4291].
    ///
    /// [RFC 7346]: https://tools.ietf.org/html/rfc7346
    /// [RFC 4291]: https://tools.ietf.org/html/rfc4291
    pub const fn is_admin_local_multicast(&self) -> bool {
        matches!(self.multicast_scope(), Some(MulticastScopeV6::AdminLocal))
    }

    /// Return `true` iff this address is a site-local multicast address
    /// (scope 5) as defined in [RFC 7346] and [RFC 4291].
    ///
    /// [RFC 7346]: https://tools.ietf.org/html/rfc7346
    /// [RFC 4291]: https://tools.ietf.org/html/rfc4291
    pub const fn is_site_local_multicast(&self) -> bool {
        matches!(self.multicast_scope(), Some(MulticastScopeV6::SiteLocal))
    }

    /// Return `true` iff this address is an organization-local multicast
    /// address (scope 8) as defined in [RFC 7346] and [RFC 4291].
    ///
    /// [RFC 7346]: https://tools.ietf.org/html/rfc7346
    /// [RFC 4291]: https://tools.ietf.org/html/rfc4291
    pub const fn is_org_local_multicast(&self) -> bool {
        matches!(
            self.multicast_scope(),
            Some(MulticastScopeV6::OrganizationLocal)
        )
    }

    /// Return `true` iff this subnet is in a loopback address range.
    pub const fn is_loopback(&self) -> bool {
        self.addr.is_loopback()
    }

    /// Return the number of addresses contained within this subnet or None for
    /// a /0 subnet whose value would be one larger than can be represented in
    /// a `u128`.
    pub const fn size(&self) -> Option<u128> {
        1u128.checked_shl((IPV6_NET_WIDTH_MAX - self.width) as u32)
    }

    /// Return the prefix address (the base address with the mask applied).
    pub fn prefix(&self) -> Ipv6Addr {
        self.first_addr()
    }

    /// Return this net with the host bits cleared.
    #[must_use]
    pub fn clear_host(&self) -> Ipv6Net {
        Self::new_unchecked(self.prefix(), self.width)
    }

    /// Return `true` if this subnetwork is in the IPv6 Unique Local Address
    /// range defined in [RFC 4193], e.g., `fd00:/8`.
    ///
    /// [RFC 4193]: https://tools.ietf.org/html/rfc4193
    pub const fn is_unique_local(&self) -> bool {
        self.addr.is_unique_local()
    }

    /// Return the first address within this subnet.
    pub fn first_addr(&self) -> Ipv6Addr {
        let addr: u128 = self.addr.into();
        Ipv6Addr::from(addr & self.mask())
    }

    /// The broadcast address for this subnet which is also the last address.
    pub fn last_addr(&self) -> Ipv6Addr {
        let addr: u128 = self.addr.into();
        Ipv6Addr::from(addr | !self.mask())
    }

    /// Return an interator over the addresses of this subnet.
    pub fn iter(&self) -> impl Iterator<Item = Ipv6Addr> {
        Ipv6NetIter {
            next: Some(self.first_addr().into()),
            last: self.last_addr().into(),
        }
    }

    /// Return `true` if the address is within the subnet.
    pub fn contains(&self, other: Ipv6Addr) -> bool {
        let mask = self.mask();
        let addr: u128 = self.addr.into();
        let other: u128 = other.into();

        (addr & mask) == (other & mask)
    }

    /// Return the nth address within this subnet or none if `n` is larger than
    /// the size of the subnet.
    pub fn nth(&self, n: u128) -> Option<Ipv6Addr> {
        let addr: u128 = self.addr.into();
        let nth = addr.checked_add(n)?;
        (nth <= self.last_addr().into()).then_some(nth.into())
    }

    /// Returns `true` iff this subnet is wholly contained within `other`.
    pub fn is_subnet_of(&self, other: &Self) -> bool {
        other.first_addr() <= self.first_addr() && other.last_addr() >= self.last_addr()
    }

    /// Returns `true` iff `other` is wholly contained within this subnet.
    pub fn is_supernet_of(&self, other: &Self) -> bool {
        other.is_subnet_of(self)
    }

    /// Return `true` if the `other` shares any IP addresses with `self`
    /// (e.g., `self.is_subnet_of(other)`, or vice-versa).
    pub fn overlaps(&self, other: &Self) -> bool {
        let (parent, child) = if self.width <= other.width {
            (self, other)
        } else {
            (other, self)
        };

        child.is_subnet_of(parent)
    }

    /// Resize this subnet.
    ///
    /// If the new width is less than the current width the underlying address
    /// is truncated to the new width.
    ///
    /// If the new width is greater than the current width the underlying
    /// address is extended with the `fill` bits. The `fill` value is shifted
    /// so first byte of the fill is used for the first byte of the extended
    /// subnet. After shifting, the fill is truncated to not extend beyond the
    /// new width. The `fill` is applied as a logical or. If the source prefix
    /// has non-zero values in host bits and `fill` is non-zero, the result
    /// will be the logical or of the `fill` with the host bits.
    ///
    /// # Examples
    /// Basic usage:
    /// ```
    /// # use oxnet::Ipv6Net;
    /// let s56: Ipv6Net = "fd00:a:b:cc00::/56".parse().unwrap();
    /// // Extend a /56 to a /64
    /// let s64 = s56.resize(64, 0xdd).unwrap();
    /// assert_eq!(s64, "fd00:a:b:ccdd::/64".parse().unwrap());
    /// ```
    ///
    /// Non-zero values in host-bits:
    /// ```
    /// # use oxnet::Ipv6Net;
    /// let s56: Ipv6Net = "fd00:a:b:ccdd::/56".parse().unwrap();
    /// let s64 = s56.resize(64, 0).unwrap();
    /// assert_eq!(s64, "fd00:a:b:ccdd::/64".parse().unwrap());
    /// let s64 = s56.resize(64, 0xff).unwrap();
    /// assert_eq!(s64, "fd00:a:b:ccff::/64".parse().unwrap());
    /// ```
    pub fn resize(&self, width: u8, fill: u128) -> Result<Self, IpNetPrefixError> {
        if width > IPV6_NET_WIDTH_MAX {
            return Err(IpNetPrefixError(width));
        }
        match width.cmp(&self.width) {
            Ordering::Less => Ok(Self {
                addr: Ipv6Addr::from(u128::from(self.addr) & Self::mask_for_width(width)),
                width,
            }),
            Ordering::Equal => Ok(*self),
            Ordering::Greater => {
                let fill = (fill << (IPV6_NET_WIDTH_MAX - width)) & Self::mask_for_width(width);
                Ok(Self {
                    addr: Ipv6Addr::from(u128::from(self.addr) | fill),
                    width,
                })
            }
        }
    }
}

impl std::fmt::Display for Ipv6Net {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{}/{}", self.addr, self.width)
    }
}

impl std::str::FromStr for Ipv6Net {
    type Err = IpNetParseError;

    fn from_str(s: &str) -> Result<Self, Self::Err> {
        let Some((addr_str, prefix_str)) = s.split_once('/') else {
            return Err(IpNetParseError::NoPrefix);
        };

        let prefix = prefix_str.parse().map_err(IpNetParseError::InvalidPrefix)?;
        let addr = addr_str.parse().map_err(IpNetParseError::InvalidAddr)?;
        Ipv6Net::new(addr, prefix).map_err(IpNetParseError::PrefixValue)
    }
}

#[cfg(feature = "serde")]
impl<'de> serde::Deserialize<'de> for Ipv6Net {
    fn deserialize<D>(deserializer: D) -> Result<Self, D::Error>
    where
        D: serde::Deserializer<'de>,
    {
        String::deserialize(deserializer)?
            .parse()
            .map_err(<D::Error as serde::de::Error>::custom)
    }
}

#[cfg(feature = "serde")]
impl serde::Serialize for Ipv6Net {
    fn serialize<S>(&self, serializer: S) -> Result<S::Ok, S::Error>
    where
        S: serde::Serializer,
    {
        serializer.serialize_str(&format!("{self}"))
    }
}

#[cfg(feature = "schemars")]
const IPV6_NET_REGEX: &str = concat!(
    r#"^("#,
    r#"([0-9a-fA-F]{1,4}:){7,7}[0-9a-fA-F]{1,4}|"#,
    r#"([0-9a-fA-F]{1,4}:){1,7}:|"#,
    r#"([0-9a-fA-F]{1,4}:){1,6}:[0-9a-fA-F]{1,4}|"#,
    r#"([0-9a-fA-F]{1,4}:){1,5}(:[0-9a-fA-F]{1,4}){1,2}|"#,
    r#"([0-9a-fA-F]{1,4}:){1,4}(:[0-9a-fA-F]{1,4}){1,3}|"#,
    r#"([0-9a-fA-F]{1,4}:){1,3}(:[0-9a-fA-F]{1,4}){1,4}|"#,
    r#"([0-9a-fA-F]{1,4}:){1,2}(:[0-9a-fA-F]{1,4}){1,5}|"#,
    r#"[0-9a-fA-F]{1,4}:((:[0-9a-fA-F]{1,4}){1,6})|"#,
    r#":((:[0-9a-fA-F]{1,4}){1,7}|:)|"#,
    r#"fe80:(:[0-9a-fA-F]{0,4}){0,4}%[0-9a-zA-Z]{1,}|"#,
    r#"::(ffff(:0{1,4}){0,1}:){0,1}"#,
    r#"((25[0-5]|(2[0-4]|1{0,1}[0-9]){0,1}[0-9])\.){3,3}"#,
    r#"(25[0-5]|(2[0-4]|1{0,1}[0-9]){0,1}[0-9])|"#,
    r#"([0-9a-fA-F]{1,4}:){1,4}:"#,
    r#"((25[0-5]|(2[0-4]|1{0,1}[0-9]){0,1}[0-9])\.){3,3}"#,
    r#"(25[0-5]|(2[0-4]|1{0,1}[0-9]){0,1}[0-9])"#,
    r#")\/([0-9]|[1-9][0-9]|1[0-1][0-9]|12[0-8])$"#,
);

#[cfg(feature = "schemars")]
impl schemars::JsonSchema for Ipv6Net {
    fn schema_name() -> String {
        "Ipv6Net".to_string()
    }

    fn json_schema(_: &mut schemars::gen::SchemaGenerator) -> schemars::schema::Schema {
        schemars::schema::SchemaObject {
            metadata: Some(Box::new(schemars::schema::Metadata {
                title: Some("An IPv6 subnet".to_string()),
                description: Some("An IPv6 subnet, including prefix and subnet mask".to_string()),
                examples: vec!["fd12:3456::/64".into()],
                ..Default::default()
            })),
            instance_type: Some(schemars::schema::InstanceType::String.into()),
            string: Some(Box::new(schemars::schema::StringValidation {
                pattern: Some(IPV6_NET_REGEX.to_string()),
                ..Default::default()
            })),
            extensions: crate::schema_util::extension("Ipv6Net", "0.1.0"),
            ..Default::default()
        }
        .into()
    }
}

pub struct Ipv4NetIter {
    next: Option<u32>,
    last: u32,
}

impl Iterator for Ipv4NetIter {
    type Item = Ipv4Addr;

    fn next(&mut self) -> Option<Self::Item> {
        let next = self.next?;
        if next == self.last {
            self.next = None;
        } else {
            self.next = Some(next + 1)
        }
        Some(next.into())
    }

    fn nth(&mut self, n: usize) -> Option<Self::Item> {
        let next = self.next?;
        let nth = next.checked_add(n as u32)?;
        self.next = (nth <= self.last).then_some(nth);
        self.next()
    }
}

pub struct Ipv6NetIter {
    next: Option<u128>,
    last: u128,
}

impl Iterator for Ipv6NetIter {
    type Item = Ipv6Addr;

    fn next(&mut self) -> Option<Self::Item> {
        let next = self.next?;
        if next == self.last {
            self.next = None;
        } else {
            self.next = Some(next + 1)
        }
        Some(next.into())
    }

    fn nth(&mut self, n: usize) -> Option<Self::Item> {
        let next = self.next?;
        let nth = next.checked_add(n as u128)?;
        self.next = (nth <= self.last).then_some(nth);
        self.next()
    }
}

/// Error conditions that can arise from [UlaBuilder::build]
#[cfg(feature = "ula")]
#[derive(Debug, Clone)]
pub enum UlaBuildError {
    /// An error occurred using a user specified time to build a ULA
    Time(SystemTimeError),
    /// An error occurred constructing the built prefix
    Prefix(IpNetPrefixError),
}

#[cfg(feature = "ula")]
impl std::fmt::Display for UlaBuildError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Time(e) => write!(f, "invalid time provided: {e}"),
            Self::Prefix(e) => write!(f, "unable to construct ULA prefix: {e}"),
        }
    }
}

#[cfg(feature = "ula")]
impl std::error::Error for UlaBuildError {}

#[cfg(feature = "ula")]
impl From<SystemTimeError> for UlaBuildError {
    fn from(value: SystemTimeError) -> Self {
        Self::Time(value)
    }
}

#[cfg(feature = "ula")]
impl From<IpNetPrefixError> for UlaBuildError {
    fn from(value: IpNetPrefixError) -> Self {
        Self::Prefix(value)
    }
}

/// Build an IPv6 unique local address that conforms to RFC 4193.
#[cfg(feature = "ula")]
#[derive(Default)]
pub struct UlaBuilder {
    date: Option<SystemTime>,
    id: Option<Vec<u8>>,
}

#[cfg(feature = "ula")]
impl UlaBuilder {
    /// Set the ULA id.
    pub fn id(&mut self, id: impl AsRef<[u8]>) -> &mut Self {
        self.id = Some(id.as_ref().to_vec());
        self
    }

    /// Set the ULA generation date.
    pub fn date(&mut self, date: SystemTime) -> &mut Self {
        self.date = Some(date);
        self
    }

    /// Produce the Ipv6Net from the builder.
    ///
    /// This will produce a /48 with `fd` as the leading 8 bits followed by 40
    /// random bits that are determined according to the algorithm in RFC 4193
    /// section 3.2.2. Subsequent modification such as resizing to a /56 or /64
    /// can be accomplished with [`Ipv6Net::resize`].
    pub fn build(&self) -> Result<Ipv6Net, UlaBuildError> {
        use sha1::{Digest, Sha1};
        use std::time::SystemTime;

        // Get or generate ID (8 bytes)
        let id: Vec<u8> = self.id.clone().unwrap_or_else(|| {
            let mut rng = rand::rng();
            rng.random::<[u8; 8]>().to_vec()
        });

        // Get time and convert to NTP format
        let time = self.date.unwrap_or_else(SystemTime::now);
        let ntp_time = system_time_to_ntp(time)?;

        // Hash the inputs per RFC 4193
        let mut hasher = Sha1::new();
        hasher.update(ntp_time.to_be_bytes());
        hasher.update(&id);
        let hash = hasher.finalize();

        // Extract 40 bits (5 bytes) for Global ID
        let global_id = &hash[..5];

        // Build the fd00::/48 prefix
        // Format: fd + 40-bit Global ID + 16-bit Subnet ID (0 for /48)
        let addr = Ipv6Addr::new(
            0xfd00 | (global_id[0] as u16),
            u16::from_be_bytes([global_id[1], global_id[2]]),
            u16::from_be_bytes([global_id[3], global_id[4]]),
            0,
            0,
            0,
            0,
            0,
        );

        Ok(Ipv6Net::new(addr, 48)?)
    }
}

#[cfg(feature = "ula")]
fn system_time_to_ntp(time: SystemTime) -> Result<u64, SystemTimeError> {
    use std::time::UNIX_EPOCH;

    // NTP epoch is 1900-01-01 00:00:00 UTC
    // Unix epoch is 1970-01-01 00:00:00 UTC
    // Difference is 70 years = 2208988800 seconds
    const NTP_UNIX_OFFSET: u64 = 2208988800;

    let duration = time.duration_since(UNIX_EPOCH)?;
    let secs = duration.as_secs() + NTP_UNIX_OFFSET;
    let frac = ((duration.subsec_nanos() as u64) << 32) / 1_000_000_000;

    Ok((secs << 32) | frac)
}

#[cfg(feature = "ipnetwork")]
mod ipnetwork_feature {
    use super::*;
    use ipnetwork::{IpNetwork, Ipv4Network, Ipv6Network};

    impl From<IpNetwork> for IpNet {
        fn from(value: IpNetwork) -> Self {
            match value {
                IpNetwork::V4(net) => Self::V4(net.into()),
                IpNetwork::V6(net) => Self::V6(net.into()),
            }
        }
    }

    impl From<IpNet> for IpNetwork {
        fn from(value: IpNet) -> Self {
            match value {
                IpNet::V4(net) => Self::V4(net.into()),
                IpNet::V6(net) => Self::V6(net.into()),
            }
        }
    }

    impl From<Ipv4Network> for Ipv4Net {
        fn from(value: Ipv4Network) -> Self {
            Self {
                addr: value.ip(),
                width: value.prefix(),
            }
        }
    }

    impl From<Ipv4Net> for Ipv4Network {
        fn from(value: Ipv4Net) -> Self {
            Self::new(value.addr, value.width).unwrap()
        }
    }

    impl From<Ipv6Network> for Ipv6Net {
        fn from(value: Ipv6Network) -> Self {
            Self {
                addr: value.ip(),
                width: value.prefix(),
            }
        }
    }

    impl From<Ipv6Net> for Ipv6Network {
        fn from(value: Ipv6Net) -> Self {
            Self::new(value.addr, value.width).unwrap()
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[cfg(feature = "schemars")]
    #[test]
    fn test_ipv6_regex() {
        let re = regress::Regex::new(IPV6_NET_REGEX).unwrap();
        for case in [
            "1:2:3:4:5:6:7:8",
            "1:a:2:b:3:c:4:d",
            "1::",
            "::1",
            "::",
            "1::3:4:5:6:7:8",
            "1:2::4:5:6:7:8",
            "1:2:3::5:6:7:8",
            "1:2:3:4::6:7:8",
            "1:2:3:4:5::7:8",
            "1:2:3:4:5:6::8",
            "1:2:3:4:5:6:7::",
            "2001::",
            "fd00::",
            "::100:1",
            "fd12:3456::",
        ] {
            for prefix in 0..=128 {
                let net = format!("{case}/{prefix}");
                assert!(
                    re.find(&net).is_some(),
                    "Expected to match IPv6 case: {prefix}",
                );
            }
        }
    }

    #[test]
    fn test_ipv4_net_operations() {
        let x: IpNet = "0.0.0.0/0".parse().unwrap();
        assert_eq!(x, IpNet::V4("0.0.0.0/0".parse().unwrap()));
    }

    #[cfg(all(feature = "schemars", feature = "serde"))]
    #[test]
    fn test_ipnet_serde() {
        let net_str = "fd00:2::/32";
        let net: IpNet = net_str.parse().unwrap();
        let ser = serde_json::to_string(&net).unwrap();

        assert_eq!(format!(r#""{net_str}""#), ser);
        let net_des = serde_json::from_str::<IpNet>(&ser).unwrap();
        assert_eq!(net, net_des);

        let net_str = "fd00:47::1/64";
        let net: IpNet = net_str.parse().unwrap();
        let ser = serde_json::to_string(&net).unwrap();

        assert_eq!(format!(r#""{net_str}""#), ser);
        let net_des = serde_json::from_str::<IpNet>(&ser).unwrap();
        assert_eq!(net, net_des);

        let net_str = "192.168.1.1/16";
        let net: IpNet = net_str.parse().unwrap();
        let ser = serde_json::to_string(&net).unwrap();

        assert_eq!(format!(r#""{net_str}""#), ser);
        let net_des = serde_json::from_str::<IpNet>(&ser).unwrap();
        assert_eq!(net, net_des);

        let net_str = "0.0.0.0/0";
        let net: IpNet = net_str.parse().unwrap();
        let ser = serde_json::to_string(&net).unwrap();

        assert_eq!(format!(r#""{net_str}""#), ser);
        let net_des = serde_json::from_str::<IpNet>(&ser).unwrap();
        assert_eq!(net, net_des);
    }

    #[test]
    fn test_ipnet_size() {
        let net = Ipv4Net::host_net("1.2.3.4".parse().unwrap());
        assert_eq!(net.size(), Some(1));
        assert_eq!(net.width(), 32);
        assert_eq!(net.mask(), 0xffff_ffff);
        assert_eq!(net.mask_addr(), Ipv4Addr::new(0xff, 0xff, 0xff, 0xff));

        let net = Ipv4Net::new("1.2.3.4".parse().unwrap(), 24).unwrap();
        assert_eq!(net.size(), Some(256));
        assert_eq!(net.width(), 24);
        assert_eq!(net.mask(), 0xffff_ff00);
        assert_eq!(net.mask_addr(), Ipv4Addr::new(0xff, 0xff, 0xff, 0));

        let net = Ipv4Net::new("0.0.0.0".parse().unwrap(), 0).unwrap();
        assert_eq!(net.size(), None);
        assert_eq!(net.width(), 0);
        assert_eq!(net.mask(), 0);
        assert_eq!(net.mask_addr(), Ipv4Addr::new(0, 0, 0, 0));

        let net = Ipv6Net::host_net("fd00:47::1".parse().unwrap());
        assert_eq!(net.size(), Some(1));
        assert_eq!(net.width(), 128);
        assert_eq!(net.mask(), 0xffff_ffff_ffff_ffff_ffff_ffff_ffff_ffff);
        assert_eq!(
            net.mask_addr(),
            Ipv6Addr::new(0xffff, 0xffff, 0xffff, 0xffff, 0xffff, 0xffff, 0xffff, 0xffff)
        );

        let net = Ipv6Net::new("fd00:47::1".parse().unwrap(), 56).unwrap();
        assert_eq!(net.size(), Some(0x0000_0000_0000_0100_0000_0000_0000_0000));
        assert_eq!(net.width(), 56);
        assert_eq!(net.mask(), 0xffff_ffff_ffff_ff00_0000_0000_0000_0000);
        assert_eq!(
            net.mask_addr(),
            Ipv6Addr::new(0xffff, 0xffff, 0xffff, 0xff00, 0, 0, 0, 0)
        );
    }

    #[test]
    fn test_iter() {
        let ipnet = Ipv4Net::new(Ipv4Addr::new(0, 0, 0, 0), 0).unwrap();

        let actual = ipnet.addr_iter().take(5).collect::<Vec<_>>();
        let expected = (0..5).map(Ipv4Addr::from).collect::<Vec<_>>();
        assert_eq!(actual, expected);

        let actual = ipnet.addr_iter().skip(5).take(10).collect::<Vec<_>>();
        let expected = (5..15).map(Ipv4Addr::from).collect::<Vec<_>>();
        assert_eq!(actual, expected);

        let ipnet = Ipv6Net::new(Ipv6Addr::new(0, 0, 0, 0, 0, 0, 0, 0), 0).unwrap();

        let actual = ipnet.iter().take(5).collect::<Vec<_>>();
        let expected = (0..5).map(Ipv6Addr::from).collect::<Vec<_>>();
        assert_eq!(actual, expected);

        let actual = ipnet.iter().skip(5).take(10).collect::<Vec<_>>();
        let expected = (5..15).map(Ipv6Addr::from).collect::<Vec<_>>();
        assert_eq!(actual, expected);
    }

    #[test]
    fn test_contains() {
        let default_v4: IpNet = "0.0.0.0/0".parse().unwrap();
        let private_v4: IpNet = "10.0.0.0/8".parse().unwrap();
        let privater_v4_c0: IpNet = "10.0.0.0/9".parse().unwrap();
        let privater_v4_c1: IpNet = "10.128.0.0/9".parse().unwrap();

        assert!(private_v4.is_subnet_of(&default_v4));
        assert!(privater_v4_c0.is_subnet_of(&default_v4));
        assert!(privater_v4_c0.is_subnet_of(&private_v4));
        assert!(privater_v4_c1.is_subnet_of(&default_v4));
        assert!(privater_v4_c1.is_subnet_of(&private_v4));

        assert!(private_v4.is_supernet_of(&privater_v4_c0));
        assert!(private_v4.is_supernet_of(&privater_v4_c1));

        assert!(!privater_v4_c0.overlaps(&privater_v4_c1));
        assert!(!privater_v4_c1.overlaps(&privater_v4_c0));
        assert!(privater_v4_c0.overlaps(&privater_v4_c0));
        assert!(privater_v4_c0.overlaps(&private_v4));
        assert!(private_v4.overlaps(&privater_v4_c0));

        let child_ip: IpNet = "10.128.20.20/16".parse().unwrap();
        assert!(child_ip.is_subnet_of(&privater_v4_c1));
        assert!(!child_ip.is_subnet_of(&privater_v4_c0));
    }

    #[test]
    fn test_is_network_addr() {
        let v4_net: IpNet = "127.0.0.0/8".parse().unwrap();
        let v4_host: IpNet = "127.0.0.1/8".parse().unwrap();
        let v6_net: IpNet = "fd00:1234:5678::/48".parse().unwrap();
        let v6_host: IpNet = "fd00:1234:5678::7777/48".parse().unwrap();

        assert!(v4_net.is_network_address());
        assert!(!v4_host.is_network_address());
        assert!(v6_net.is_network_address());
        assert!(!v6_host.is_network_address());

        // We don't return a `.network()` for a /31 or /32, but the host bits
        // are zero in these addresses (i.e., they're in a canonical form).
        let two_addr: IpNet = "10.7.7.64/31".parse().unwrap();
        let one_addr: IpNet = "10.7.7.64/32".parse().unwrap();
        assert!(two_addr.is_network_address());
        assert!(one_addr.is_network_address());

        // The IpNet as used in a default route should be considered valid in
        // this form.
        let unspec: IpNet = "0.0.0.0/0".parse().unwrap();
        assert!(unspec.is_network_address());
    }

    #[test]
    fn test_is_multicast_with_scopes() {
        // IPv4 multicast tests (224.0.0.0/4 is the IPv4 multicast range)
        let v4_mcast: IpNet = "224.0.0.1/32".parse().unwrap();
        let v4_not_mcast: IpNet = "192.168.1.1/24".parse().unwrap();

        assert!(v4_mcast.is_multicast());
        assert!(!v4_not_mcast.is_multicast());

        // IPv6 multicast tests (ff00::/8 is the IPv6 multicast range)
        let v6_mcast: IpNet = "ff02::1/128".parse().unwrap();
        let v6_not_mcast: IpNet = "2001:db8::1/64".parse().unwrap();

        assert!(v6_mcast.is_multicast());
        assert!(!v6_not_mcast.is_multicast());

        // Test for site-local multicast (scope 5)
        let v6_site_local_mcast: IpNet = "ff05::1/128".parse().unwrap();
        // Test for organization-local multicast (scope 8)
        let v6_org_local_mcast: IpNet = "ff08::1/128".parse().unwrap();
        // Test for admin-local multicast (scope 4)
        let v6_admin_local_mcast: IpNet = "ff04::1/128".parse().unwrap();
        // Test for a multicast address that is not admin scoped (link-local, scope 2)
        let v6_link_local_mcast: IpNet = "ff02::1/128".parse().unwrap();

        // Test admin scoped multicast (covers scopes 4, 5, 8 for IPv6, 239/8 for IPv4)
        assert!(v6_admin_local_mcast.is_admin_scoped_multicast());
        assert!(v6_site_local_mcast.is_admin_scoped_multicast());
        assert!(v6_org_local_mcast.is_admin_scoped_multicast());
        assert!(!v6_link_local_mcast.is_admin_scoped_multicast()); // scope 2 is not administratively configured
        assert!(!v6_not_mcast.is_admin_scoped_multicast());

        // Test IPv4 admin scoped (239.0.0.0/8)
        let v4_admin_scoped: IpNet = "239.0.0.1/32".parse().unwrap();
        let v4_admin_scoped_range: IpNet = "239.192.0.0/16".parse().unwrap();
        assert!(v4_admin_scoped.is_admin_scoped_multicast());
        assert!(v4_admin_scoped_range.is_admin_scoped_multicast());
        assert!(!v4_mcast.is_admin_scoped_multicast());

        // Test IPv6 admin-local multicast (scope 4) - IPv4 does not have this
        assert!(!v6_site_local_mcast.is_admin_local_multicast());
        assert!(!v6_org_local_mcast.is_admin_local_multicast());
        assert!(v6_admin_local_mcast.is_admin_local_multicast());
        assert!(!v6_link_local_mcast.is_admin_local_multicast());
        assert!(!v6_not_mcast.is_admin_local_multicast());
        assert!(!v4_mcast.is_admin_local_multicast()); // IPv4 does not have admin-local
        assert!(!v4_admin_scoped.is_admin_local_multicast()); // IPv4 does not have admin-local

        // Test IPv4 local multicast (239.255.0.0/16) - IPv6 does not have this
        let v4_local_mcast: IpNet = "239.255.0.1/32".parse().unwrap();
        let v4_local_mcast_range: IpNet = "239.255.128.0/24".parse().unwrap();
        let v4_not_local: IpNet = "239.254.255.255/32".parse().unwrap();
        assert!(v4_local_mcast.is_local_multicast());
        assert!(v4_local_mcast_range.is_local_multicast());
        assert!(!v4_not_local.is_local_multicast());
        assert!(!v4_mcast.is_local_multicast()); // 224.0.0.1 is not in 239.255/16
        assert!(!v6_admin_local_mcast.is_local_multicast()); // IPv6 does not have local scope

        // Test site-local multicast (scope 5)
        assert!(v6_site_local_mcast.is_site_local_multicast());
        assert!(!v6_org_local_mcast.is_site_local_multicast());
        assert!(!v6_admin_local_mcast.is_site_local_multicast());
        assert!(!v6_link_local_mcast.is_site_local_multicast());
        assert!(!v6_not_mcast.is_site_local_multicast());
        assert!(!v4_mcast.is_site_local_multicast());

        // Test organization-local multicast
        // IPv6 (scope 8)
        assert!(!v6_site_local_mcast.is_org_local_multicast());
        assert!(v6_org_local_mcast.is_org_local_multicast());
        assert!(!v6_admin_local_mcast.is_org_local_multicast());
        assert!(!v6_link_local_mcast.is_org_local_multicast());
        assert!(!v6_not_mcast.is_org_local_multicast());

        // IPv4 (239.192.0.0/14)
        let v4_org_local_mcast: IpNet = "239.192.0.1/32".parse().unwrap();
        let v4_org_local_mcast_end: IpNet = "239.195.255.255/32".parse().unwrap();
        let v4_not_org_local: IpNet = "239.196.0.0/32".parse().unwrap();
        assert!(v4_org_local_mcast.is_org_local_multicast());
        assert!(v4_org_local_mcast_end.is_org_local_multicast());
        assert!(!v4_not_org_local.is_org_local_multicast());
        assert!(!v4_mcast.is_org_local_multicast()); // 224.0.0.1 is not in 239.192/14
    }

    #[test]
    fn test_ipv6_multicast_scope() {
        use MulticastScopeV6::*;

        let link_local: Ipv6Net = "ff02::1/128".parse().unwrap();
        let admin_local: Ipv6Net = "ff04::1/128".parse().unwrap();
        let site_local: Ipv6Net = "ff05::1/128".parse().unwrap();
        let org_local: Ipv6Net = "ff08::1/128".parse().unwrap();
        let global: Ipv6Net = "ff0e::1/128".parse().unwrap();
        let not_mcast: Ipv6Net = "2001:db8::1/64".parse().unwrap();

        assert_eq!(link_local.multicast_scope(), Some(LinkLocal));
        assert_eq!(admin_local.multicast_scope(), Some(AdminLocal));
        assert_eq!(site_local.multicast_scope(), Some(SiteLocal));
        assert_eq!(org_local.multicast_scope(), Some(OrganizationLocal));
        assert_eq!(global.multicast_scope(), Some(Global));
        assert_eq!(not_mcast.multicast_scope(), None);

        // Test is_admin_scoped_multicast
        assert!(!LinkLocal.is_admin_scoped_multicast());
        assert!(AdminLocal.is_admin_scoped_multicast());
        assert!(SiteLocal.is_admin_scoped_multicast());
        assert!(OrganizationLocal.is_admin_scoped_multicast());
        assert!(!Global.is_admin_scoped_multicast());
    }

    #[cfg(feature = "ula")]
    #[test]
    fn test_ipv6_ula_builder() {
        // ULAs built without any parameters should result in a random /48 in
        // fd::/8.
        let ula1 = UlaBuilder::default().build().unwrap();
        let ula2 = UlaBuilder::default().build().unwrap();
        assert_eq!(ula1.width(), 48);
        assert_ne!(ula1, ula2);

        // If the id is not specified, it will be random, so these
        // should still not match.
        let t = SystemTime::now();
        let ula1 = UlaBuilder::default().date(t).build().unwrap();
        let ula2 = UlaBuilder::default().date(t).build().unwrap();
        assert_ne!(ula1, ula2);

        // Builders where the date and ID are specified should be
        // deterministic.
        let ula1 = UlaBuilder::default()
            .date(t)
            .id(vec![1, 2, 3, 4])
            .build()
            .unwrap();
        let ula2 = UlaBuilder::default()
            .date(t)
            .id(vec![1, 2, 3, 4])
            .build()
            .unwrap();
        assert_eq!(ula1, ula2);
    }

    #[test]
    fn test_ipv6_resize() {
        let s56: Ipv6Net = "fd00:a:b:cc00::/56".parse().unwrap();

        // Extend a /56 to a /64
        let s64 = s56.resize(64, 0xdd).unwrap();
        assert_eq!(s64, "fd00:a:b:ccdd::/64".parse().unwrap());

        // Truncate a /56 to a /48
        let s48 = s56.resize(48, 0).unwrap();
        assert_eq!(s48, "fd00:a:b::/48".parse().unwrap());

        // Extending to a /200 should be an error
        assert_eq!(s56.resize(200, 0), Result::Err(IpNetPrefixError(200)));

        // Operating on non-canonical form
        let s56: Ipv6Net = "fd00:a:b:ccdd::/56".parse().unwrap();
        let s64 = s56.resize(64, 0).unwrap();
        assert_eq!(s64, "fd00:a:b:ccdd::/64".parse().unwrap());
        let s64 = s56.resize(64, 0xff).unwrap();
        assert_eq!(s64, "fd00:a:b:ccff::/64".parse().unwrap());
    }

    #[test]
    fn test_ipv4_resize() {
        let s16: Ipv4Net = "10.1.0.0/16".parse().unwrap();

        // Extend a /16 to a /24
        let s24 = s16.resize(24, 2).unwrap();
        assert_eq!(s24, "10.1.2.0/24".parse().unwrap());

        // Truncate a /16 to a /8
        let s8 = s24.resize(8, 0).unwrap();
        assert_eq!(s8, "10.0.0.0/8".parse().unwrap());

        // Extending to a /40 should be an error
        assert_eq!(s16.resize(40, 0), Result::Err(IpNetPrefixError(40)));

        // Operating on non-canonical form
        let s16: Ipv4Net = "10.1.2.3/16".parse().unwrap();
        // Extend a /16 to a /24
        let s24 = s16.resize(24, 0).unwrap();
        assert_eq!(s24, "10.1.2.3/24".parse().unwrap());
        let s24 = s16.resize(24, 255).unwrap();
        assert_eq!(s24, "10.1.255.3/24".parse().unwrap());
    }

    #[test]
    fn test_ipv4_clear_host() {
        let net: IpNet = "1.2.3.4/32".parse().unwrap();
        let clear = net.clear_host();
        assert_eq!(clear, "1.2.3.4/32".parse().unwrap());

        let net: IpNet = "1.2.3.4/24".parse().unwrap();
        let clear = net.clear_host();
        assert_eq!(clear, "1.2.3.0/24".parse().unwrap());

        let net: IpNet = "1.2.3.4/16".parse().unwrap();
        let clear = net.clear_host();
        assert_eq!(clear, "1.2.0.0/16".parse().unwrap());

        let net: IpNet = "1.2.3.4/8".parse().unwrap();
        let clear = net.clear_host();
        assert_eq!(clear, "1.0.0.0/8".parse().unwrap());

        let net: IpNet = "1.2.3.4/0".parse().unwrap();
        let clear = net.clear_host();
        assert_eq!(clear, "0.0.0.0/0".parse().unwrap());

        for w in 0..=32u8 {
            let net = Ipv4Net::new_unchecked(Ipv4Addr::from(u32::MAX), w);
            let mask = u32::MAX.checked_shl(32 - u32::from(w)).unwrap_or(0);
            assert_eq!(
                net.clear_host(),
                Ipv4Net::new_unchecked(Ipv4Addr::from(mask), w),
            );
        }
    }

    #[test]
    fn test_ipv6_clear_host() {
        let net: IpNet = "fd99:1:2:3:4:5:6:7/128".parse().unwrap();
        let clear = net.clear_host();
        assert_eq!(clear, "fd99:1:2:3:4:5:6:7/128".parse().unwrap());

        let net: IpNet = "fd99:1:2:3:4:5:6:7/64".parse().unwrap();
        let clear = net.clear_host();
        assert_eq!(clear, "fd99:1:2:3::/64".parse().unwrap());

        let net: IpNet = "fd99:1:2:3:4:5:6:7/48".parse().unwrap();
        let clear = net.clear_host();
        assert_eq!(clear, "fd99:1:2::/48".parse().unwrap());

        let net: IpNet = "fd99:1:2:3:4:5:6:7/32".parse().unwrap();
        let clear = net.clear_host();
        assert_eq!(clear, "fd99:1::/32".parse().unwrap());

        let net: IpNet = "fd99:1:2:3:4:5:6:7/16".parse().unwrap();
        let clear = net.clear_host();
        assert_eq!(clear, "fd99::/16".parse().unwrap());

        let net: IpNet = "fd99:1:2:3:4:5:6:7/8".parse().unwrap();
        let clear = net.clear_host();
        assert_eq!(clear, "fd00::/8".parse().unwrap());

        let net: IpNet = "fd99:1:2:3:4:5:6:7/0".parse().unwrap();
        let clear = net.clear_host();
        assert_eq!(clear, "::/0".parse().unwrap());

        for w in 0..=128u8 {
            let net = Ipv6Net::new_unchecked(Ipv6Addr::from(u128::MAX), w);
            let mask = u128::MAX.checked_shl(128 - u32::from(w)).unwrap_or(0);
            assert_eq!(
                net.clear_host(),
                Ipv6Net::new_unchecked(Ipv6Addr::from(mask), w),
            );
        }
    }
}
