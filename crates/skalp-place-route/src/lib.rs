//! Native FPGA Place and Route for SKALP
//!
//! This crate provides native Rust place and route for iCE40 FPGAs,
//! eliminating the dependency on external tools like nextpnr while
//! maintaining IceStorm bitstream compatibility.
//!
//! # Overview
//!
//! The place and route flow consists of:
//! 1. **Device Database**: Architecture description for iCE40 FPGAs
//! 2. **Placement**: Analytical placement with simulated annealing refinement
//! 3. **Routing**: PathFinder negotiated congestion routing with A*
//! 4. **Bitstream**: IceStorm-compatible ASCII and binary formats
//! 5. **Timing**: Static timing analysis with iCE40 delay models
//!
//! # Example
//!
//! ```ignore
//! use skalp_place_route::{place_and_route, PnrConfig, Ice40Variant};
//! use skalp_lir::gate_netlist::GateNetlist;
//!
//! // Get netlist from technology mapping
//! let netlist: GateNetlist = /* from skalp-lir */;
//!
//! // Run place and route
//! let result = place_and_route(&netlist, Ice40Variant::Hx8k, PnrConfig::default())?;
//!
//! // Write bitstream
//! result.bitstream.write_to_file(Path::new("output.bin"))?;
//! ```
//!
//! Designs mapped onto a PDK's standard cells are placed by [`asic`]:
//! LEF and DEF, floorplan, global placement, legalization, refinement.
//!
//! Both placers start from the same analytical placement ([`analytic`]):
//! the nets as springs, the solver, and the rounds that pull a placement
//! for the least wire and one the target has room for together. What a
//! target has room for, making a placement legal, timing and routing are
//! each target's own.
//!
//! # Supported Devices
//!
//! - iCE40 HX1K, HX4K, HX8K
//! - iCE40 LP1K, LP4K, LP8K
//! - iCE40 UP5K
//!
//! # Algorithms
//!
//! ## Placement
//! - Analytical placement using quadratic wirelength minimization
//! - Legalization to valid BEL sites
//! - Simulated annealing refinement with HPWL cost
//!
//! ## Routing
//! - A* shortest path finding
//! - PathFinder negotiated congestion routing
//! - Global clock/reset routing through dedicated resources
//!
//! ## Timing
//! - Static timing analysis with iCE40 delay models
//! - Setup/hold checking
//! - Critical path reporting

pub mod analytic;
pub mod asic;
pub mod bitstream;
pub mod boards;
pub mod clock_routing;
pub mod collections;
pub mod device;
pub mod error;
pub mod packing;
pub mod placer;
pub mod pnr;
pub mod programmer;
pub mod router;
pub mod timing;
pub mod utils;

// Re-export main types for convenience
pub use bitstream::{Bitstream, BitstreamConfig, BitstreamFormat, BitstreamGenerator};
pub use device::ecp5::{Ecp5Device, Ecp5Tile, Ecp5Variant};
pub use device::ice40::{Ice40ChipDb, Ice40Device, Ice40Variant};
pub use device::nexus::{NexusDevice, NexusTile, NexusVariant};
pub use device::xc7::{Xc7Device, Xc7Tile, Xc7Variant};
pub use device::{
    Bel, BelId, BelType, CarryChainLayout, CarrySlot, CellPin, Device, DeviceFamily, DeviceStats,
    PackagePins, Pip, PipId, Tile, TileType, Wire, WireId, WireType,
};
pub use error::{PlaceRouteError, Result};
pub use placer::{
    BelConstraint, FrequencyConstraint, IoConstraints, PinConstraint, PlacementAlgorithm,
    PlacementLoc, PlacementRegion, PlacementResult, Placer, PlacerConfig, PullResistor, PullType,
    RegionConstraint, ReplicatedDriver, Replication, ReplicationConfig, REPLICA_OF_PARAM,
};
pub use pnr::{
    auto_configure_pll, place_and_route, place_and_route_ecp5, place_and_route_hx1k,
    place_and_route_hx8k, place_and_route_nexus, place_and_route_up5k,
    place_and_route_with_closure, place_and_route_xc7, BundleTiming, PnrConfig, PnrResult,
    RoutedNetlist,
};
pub use router::{BranchInfo, Route, Router, RouterConfig, RoutingAlgorithm, RoutingResult};
pub use timing::{DelayModel, TimingAnalyzer, TimingConfig, TimingDrivenPlacer, TimingReport};

// Packing and utilities
pub use packing::{
    CarryChain, CellPacker, DffConfig, PackedCell, PackedCellType, PackingResult, PackingStats,
};
pub use utils::{BramContent, BramSwapper, PllCalculator, PllConfig};

// Programmer support (requires "programmer" feature)
#[cfg(feature = "programmer")]
pub use programmer::{detect_boards, program_ice40, FtdiDevice, Ice40Programmer};
pub use programmer::{BoardConfig, FtdiPinConfig, ProgramResult};
