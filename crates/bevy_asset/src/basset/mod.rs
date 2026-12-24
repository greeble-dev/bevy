//! Basset proof of concept.

use crate::{
    basset::{
        action::{LoadPath, LoadPathFunction},
        cache::{ActionCacheKey, MemoryAndFileCache},
        dependency_graph::DependencyGraph,
        publisher::{
            write_pack_file, MetaAndAssetReader, PublishDependency, PublishInput, ReadablePackFile,
            StagedAsset, WritablePackFile,
        },
        standalone::{
            load_standalone_asset, read_standalone_asset, save_standalone_asset,
            write_standalone_asset, StandaloneAssetData,
        },
    },
    io::{AssetReaderError, AssetSourceId, AssetSources},
    meta::{AssetActionMinimal, AssetMetaMinimal},
    saver::{ErasedPolyAssetSaver, ErasedUniAssetSaver, PolyAssetSaver},
    Asset, AssetApp, AssetDependency, AssetLoadError, AssetLoaderError, AssetPath, AssetServer,
    ErasedAssetLoader, Handle, LoaderDependency, ParseAssetPathError, PolyAssetLoader,
};
use alloc::{
    boxed::Box,
    string::{String, ToString},
    sync::Arc,
    vec,
    vec::Vec,
};
use atomicow::CowArc;
use bevy_app::{App, Plugin};
use bevy_asset::{
    io::Reader,
    meta::Settings,
    saver::{AssetSaver, ErasedAssetSaver},
    AssetRef, ErasedLoadedAsset, LoadContext, LoadedAsset,
};
use bevy_ecs::{error::BevyError, reflect::AppTypeRegistry, world::FromWorld};
use bevy_platform::collections::{hash_map::Entry, HashMap, HashSet};
use bevy_reflect::{
    reflect_trait,
    serde::{
        DeserializeWithRegistry, ReflectDeserializeWithRegistry, ReflectDeserializer,
        ReflectSerializeWithRegistry, ReflectSerializer, SerializeWithRegistry,
        TypedReflectDeserializer,
    },
    PartialReflect, Reflect, ReflectDeserialize, ReflectFromReflect, ReflectSerialize, TypeInfo,
    TypePath, TypeRegistry, TypeRegistryArc,
};
use bevy_tasks::{BoxedFuture, ConditionalSendFuture};
use core::{
    any::{type_name, Any, TypeId},
    fmt::{Debug, Display},
    hash::{Hash, Hasher},
    ops::Deref,
    panic::AssertUnwindSafe,
    result::Result,
};
use futures_lite::FutureExt;
use serde::{
    de::{DeserializeSeed, MapAccess, SeqAccess, Visitor},
    ser::SerializeStruct,
    Deserialize, Deserializer, Serialize, Serializer,
};
use std::{
    format,
    path::{Path, PathBuf},
    time::Instant,
};
use thiserror::Error;
use tracing::info;

mod blob;
pub mod cache;
mod dependency_graph;
pub mod publisher;
pub mod standalone;

// XXX TODO: Is this necessary any more? Maybe just fold into `AssetPlugin`.
pub struct BassetPlugin;

impl Plugin for BassetPlugin {
    fn build(&self, app: &mut App) {
        app.init_poly_asset_loader::<BassetLoader>();
    }
}

/// An `AssetPath` without a label.
//
// XXX TODO: Maybe think more about the name. "root asset" does match other parts
// of the asset system, but it's a bit ambiguous. E.g. publishing wants a list
// of "root assets", but they're the roots of the publishing tree.
#[derive(Eq, PartialEq, Ord, PartialOrd, Hash, Clone, Default, Reflect)]
#[reflect(opaque)]
#[reflect(Serialize, Deserialize)]
pub struct RootAssetPath<'a> {
    pub(crate) source: AssetSourceId<'a>,
    pub(crate) path: CowArc<'a, Path>,
}

impl<'a> RootAssetPath<'a> {
    pub fn new(source: AssetSourceId<'a>, path: CowArc<'a, Path>) -> Self {
        Self { source, path }
    }

    // Remove the label from an `AssetPath`, returning a `RootAssetPath`.
    //
    // XXX TODO: Review. Could have been done as `impl From<AssetPath>`, but
    // I'm erring on the side of explicitness for now.
    //
    // XXX TODO: Maybe should be named `new_without_label`? Could be confusing
    // when the signature is quite different to `AssetPath::without_label`.
    pub fn without_label(value: AssetPath<'a>) -> RootAssetPath<'a> {
        Self {
            // XXX TODO: Avoid clones?
            source: value.source().clone_owned(),
            path: CowArc::from(PathBuf::from(value.path())),
        }
    }

    // Add a label, returning an `AssetPath`.
    pub fn with_label(self, label: impl Into<CowArc<'a, str>>) -> AssetPath<'a> {
        AssetPath::from(self).with_label(label)
    }

    pub fn with_optional_label(self, label: Option<impl Into<CowArc<'a, str>>>) -> AssetPath<'a> {
        if let Some(label) = label {
            AssetPath::from(self).with_label(label.into())
        } else {
            AssetPath::from(self)
        }
    }

    pub fn source(&self) -> &AssetSourceId<'a> {
        &self.source
    }

    pub fn path(&self) -> &Path {
        self.path.deref()
    }

    pub fn path_cow(&self) -> CowArc<'a, Path> {
        self.path.clone()
    }

    pub fn into_owned(self) -> RootAssetPath<'static> {
        RootAssetPath {
            source: self.source.into_owned(),
            path: self.path.into_owned(),
        }
    }

    pub fn clone_owned(&self) -> RootAssetPath<'static> {
        self.clone().into_owned()
    }

    // XXX TODO: Review if we're missing any other common methods from `AssetPath`.
}

impl<'a> Debug for RootAssetPath<'a> {
    fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
        Display::fmt(self, f)
    }
}

impl<'a> Display for RootAssetPath<'a> {
    fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
        if let AssetSourceId::Name(name) = self.source() {
            write!(f, "{name}://")?;
        }
        write!(f, "{}", self.path.display())?;
        Ok(())
    }
}

impl<'a> Serialize for RootAssetPath<'a> {
    fn serialize<S>(&self, serializer: S) -> Result<S::Ok, S::Error>
    where
        S: Serializer,
    {
        // XXX TODO: Implement without using AssetPath?
        AssetPath::from(self.clone()).serialize(serializer)
    }
}

impl<'a, 'de> Deserialize<'de> for RootAssetPath<'a> {
    fn deserialize<D>(deserializer: D) -> Result<Self, D::Error>
    where
        D: Deserializer<'de>,
    {
        // XXX TODO: Implement without using AssetPath?
        Ok(RootAssetPath::try_from(AssetPath::deserialize(deserializer)?).expect("XXX TODO?"))
    }
}

#[derive(Error, Debug, PartialEq, Eq)]
pub enum TryRootAssetPathError {
    #[error("Asset path must not contain a label: \"{0}\"")]
    UnexpectedLabel(AssetPath<'static>),
    #[error(transparent)]
    ParseError(#[from] ParseAssetPathError),
}

impl<'a> TryFrom<AssetPath<'a>> for RootAssetPath<'a> {
    type Error = TryRootAssetPathError;

    fn try_from(value: AssetPath<'a>) -> Result<Self, Self::Error> {
        if value.label().is_some() {
            Err(TryRootAssetPathError::UnexpectedLabel(value.clone_owned()))
        } else {
            Ok(Self::without_label(value))
        }
    }
}

impl TryFrom<String> for RootAssetPath<'static> {
    type Error = TryRootAssetPathError;

    fn try_from(value: String) -> Result<Self, Self::Error> {
        // XXX TODO: Avoid going via `AssetPath`. Although that might mean
        // reimplementing `AssetPath::parse`, which is annoying.
        // XXX TODO: Avoid `clone_owned`?
        AssetPath::try_parse(&value)?.clone_owned().try_into()
    }
}

// XXX TODO: Consider making this `TryFrom` instead of panicking. There's an
// argument that panicking is a reasonable trade-off for convenience - the
// string is static so it's most likely to come from a string literal rather
// than data.
impl From<&'static str> for RootAssetPath<'static> {
    fn from(value: &'static str) -> Self {
        AssetPath::parse(value)
            .clone_owned()
            .try_into()
            .expect("Malformed path")
    }
}

/// An `AssetRef` without a label.
#[derive(Eq, PartialEq, Hash, Clone, Debug, Reflect)]
#[reflect(opaque)]
#[reflect(SerializeWithRegistry, DeserializeWithRegistry)]
pub struct RootAssetRef {
    action: ErasedBassetAction,
}

impl RootAssetRef {
    pub fn new<P: BassetAction>(action: P) -> Self {
        Self {
            action: ErasedBassetAction::new(Arc::new(action)),
        }
    }

    // Remove the label from an `AssetRef`, returning a `RootAssetRef`.
    //
    // XXX TODO: Review. Could have been done as `impl From<AssetRef>`, but
    // I'm erring on the side of explicitness for now. Maybe `AssetRef::without_label`
    // should return `RootAssetRef`, but that's a breaking change to the interface.
    pub fn without_label(value: AssetRef<'_>) -> Self {
        Self {
            action: value.action().clone(),
        }
    }

    pub fn with_label<'a>(self, label: impl Into<CowArc<'a, str>>) -> AssetRef<'a> {
        AssetRef::from(self).with_label(label)
    }

    pub fn action(&self) -> &ErasedBassetAction {
        &self.action
    }

    // XXX TODO: See notes on `AssetRef::temporary_path_workaround`.
    pub fn temporary_path_workaround(&self) -> AssetPath<'static> {
        self.try_temporary_path_workaround()
            .unwrap_or_else(|| panic!("XXX TODO {self}"))
    }

    // XXX TODO: See notes on `AssetRef::try_temporary_path_workaround`.
    pub fn try_temporary_path_workaround(&self) -> Option<AssetPath<'static>> {
        (&*self.action.0 as &dyn Any)
            .downcast_ref::<LoadPath>()
            .map(|load_path| AssetPath::from(load_path.path.clone()))
    }
}

impl Display for RootAssetRef {
    fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
        write!(f, "{:?}", self.action)
    }
}

// XXX TODO: This is very similar to the `AssetRef` implementation. Refactor?
impl SerializeWithRegistry for RootAssetRef {
    fn serialize<S>(&self, serializer: S, registry: &TypeRegistry) -> Result<S::Ok, S::Error>
    where
        S: Serializer,
    {
        // If the action is a `LoadPath` that's just a path, serialize the path
        // as a string instead of serializing the full struct.
        //
        // XXX TODO: Review. It does make the serialized data nicer, but means
        // we require serialization formats to support `deserialize_any`.
        // See https://serde.rs/impl-deserialize.html.
        if let Some(action) = (&*self.action.0 as &dyn Any).downcast_ref::<LoadPath>()
            && let Some(minimal) = action.minimal()
        {
            minimal.serialize(serializer)
        } else {
            let mut s = serializer.serialize_struct("AssetRef", 1)?;

            s.serialize_field(
                "action",
                &ReflectSerializer::new((*self.action.0).as_partial_reflect(), registry),
            )?;

            s.end()
        }
    }
}

// XXX TODO: This is very similar to the `AssetRef` implementation. Refactor?
impl<'de> DeserializeWithRegistry<'de> for RootAssetRef {
    fn deserialize<D>(deserializer: D, registry: &TypeRegistry) -> Result<Self, D::Error>
    where
        D: Deserializer<'de>,
    {
        struct RootAssetRefVisitor<'a> {
            registry: &'a TypeRegistry,
        }

        impl<'a, 'de> Visitor<'de> for RootAssetRefVisitor<'a> {
            type Value = RootAssetRef;

            fn expecting(&self, formatter: &mut core::fmt::Formatter) -> core::fmt::Result {
                formatter.write_str("struct RootAssetRef or string")
            }

            fn visit_str<E>(self, v: &str) -> Result<RootAssetRef, E>
            where
                E: serde::de::Error,
            {
                Ok(RootAssetPath::try_from(v.to_string())
                    .expect("XXX TODO")
                    .into())
            }

            fn visit_string<E>(self, v: String) -> Result<RootAssetRef, E>
            where
                E: serde::de::Error,
            {
                Ok(RootAssetPath::try_from(v).expect("XXX TODO").into())
            }

            fn visit_seq<V>(self, mut seq: V) -> Result<RootAssetRef, V::Error>
            where
                V: SeqAccess<'de>,
            {
                let action_dyn = seq
                    .next_element_seed(ReflectDeserializer::new(self.registry))?
                    .ok_or_else(|| serde::de::Error::invalid_length(0, &self))?;

                // XXX TODO: Do we need `action_dyn.get_represented_type_info()" if we already know the type?
                let action_registration = self
                    .registry
                    .get_with_type_path(
                        action_dyn
                            .get_represented_type_info()
                            .expect("XXX TODO?")
                            .type_path(),
                    )
                    .expect("XXX TODO?");

                let action_concrete = action_registration
                    .data::<ReflectFromReflect>()
                    .unwrap()
                    .from_reflect(&*action_dyn)
                    .unwrap();

                let action = action_registration
                    .data::<ReflectBassetAction>()
                    .expect("XXX TODO?")
                    .get_boxed(action_concrete)
                    .expect("XXX TODO?");

                Ok(RootAssetRef {
                    action: ErasedBassetAction(action.into()),
                })
            }

            fn visit_map<V>(self, mut map: V) -> Result<RootAssetRef, V::Error>
            where
                V: MapAccess<'de>,
            {
                #[derive(Deserialize)]
                #[serde(field_identifier, rename_all = "lowercase")]
                enum Field {
                    Action,
                }

                let mut action = None;

                while let Some(key) = map.next_key()? {
                    match key {
                        Field::Action => {
                            if action.is_some() {
                                return Err(serde::de::Error::duplicate_field("action"));
                            }

                            let action_dyn =
                                map.next_value_seed(ReflectDeserializer::new(self.registry))?;

                            // XXX TODO: Duplicates a bunch of `visit_seq`. Refactor?
                            let action_registration = self
                                .registry
                                .get_with_type_path(
                                    action_dyn
                                        .get_represented_type_info()
                                        .expect("XXX TODO?")
                                        .type_path(),
                                )
                                .expect("XXX TODO?");

                            let action_concrete = action_registration
                                .data::<ReflectFromReflect>()
                                .unwrap()
                                .from_reflect(&*action_dyn)
                                .unwrap();

                            action = Some(
                                action_registration
                                    .data::<ReflectBassetAction>()
                                    .expect("XXX TODO?")
                                    .get_boxed(action_concrete)
                                    .expect("XXX TODO?"),
                            );
                        }
                    }
                }

                let action = action.ok_or_else(|| serde::de::Error::missing_field("action"))?;

                Ok(RootAssetRef {
                    action: ErasedBassetAction(action.into()),
                })
            }
        }

        // XXX TODO: Review decision to use `deserialize_any` over `deserialize_struct`.
        // It makes the RON look much nicer, but limits support for non-RON serializers.
        //
        // deserializer.deserialize_struct(
        //     "RootAssetRef",
        //     &["action"],
        //     RootAssetRefVisitor { registry },
        // )
        deserializer.deserialize_any(RootAssetRefVisitor { registry })
    }
}

impl From<RootAssetRef> for AssetRef<'_> {
    fn from(value: RootAssetRef) -> Self {
        Self {
            action: value.action,
            label: None,
        }
    }
}

impl TryFrom<AssetRef<'_>> for RootAssetRef {
    type Error = (); // XXX TODO?

    fn try_from(value: AssetRef<'_>) -> Result<Self, Self::Error> {
        if value.label().is_some() {
            Err(())
        } else {
            Ok(Self::without_label(value))
        }
    }
}

impl From<RootAssetPath<'_>> for RootAssetRef {
    fn from(value: RootAssetPath) -> Self {
        RootAssetRef::new(LoadPath {
            path: value.clone_owned(),
            ..Default::default()
        })
    }
}

/// XXX TODO: Document.
pub struct ApplyContext<'a> {
    // XXX TODO: Review for removal. Feels wrong making the action aware of itself.
    path: RootAssetRef,

    asset_server: &'a AssetServer,
    dependency_loading: DependencyLoading,
    env: Environment<'a>,

    // XXX TODO: Avoid this broad back reference. Currently used by `finish`
    // to find the saver via `DevelopmentActionSource::saver`.
    action_source: Option<&'a DevelopmentActionSource>,

    // XXX TODO: Review decision to make this `Option` so that values can be
    // taken and not just referenced. We probably want to support taking values
    // for efficiency (avoids a clone when the asset wants ownership) or limitations
    // (the value can't be cloned and mutated, e.g. `World`). Is there ever
    // a case where taking a value is bad? Maybe if we end up with some kinda of
    // shared value cache to avoid repeated loads of the same asset.
    value_dependees: HashMap<RootAssetRef, Option<ErasedLoadedAsset>>,
}

impl<'a> ApplyContext<'a> {
    pub fn new(
        path: RootAssetRef,
        asset_server: &'a AssetServer,
        dependency_loading: DependencyLoading,
        env: Environment<'a>,
        action_source: Option<&'a DevelopmentActionSource>,
        value_dependees: HashMap<RootAssetRef, ErasedLoadedAsset>,
    ) -> Self {
        Self {
            path,
            asset_server,
            dependency_loading,
            env,
            action_source,
            // XXX TODO: Review and see if we can do better. Consider simply
            // taking HashMap<_, Option<_>>> up-front - less precise but more
            // efficient.
            value_dependees: value_dependees
                .into_iter()
                .map(|(k, v)| (k, Some(v)))
                .collect(),
        }
    }

    // XXX TODO: Try to avoid exposing this?
    pub fn asset_server(&'a self) -> &'a AssetServer {
        self.asset_server
    }

    pub fn env(&'a self) -> &'a Environment<'a> {
        &self.env
    }
}

impl ApplyContext<'_> {
    // XXX TODO: Avoid exposing this? Currently used by `LoadPath`. Maybe
    // the logic of `LoadPath` should mostly move into `ApplyContext`.
    pub fn dependency_loading(&self) -> DependencyLoading {
        self.dependency_loading
    }

    // XXX TODO: Is it safe to expose the full `ErasedLoadedAsset`?
    pub fn erased_value_dependency(
        &mut self,
        // XXX TODO: Could get fancier with lifetimes to avoid clones?
        path: impl Into<AssetRef<'static>>,
    ) -> Result<ErasedLoadedAsset, BevyError> {
        // XXX TODO: Track which values are accessed. If any are not accessed
        // then the action might have a false dependency.
        let path = path.into();
        // XXX TODO: Avoid clone?
        // XXX TODO: Reduce duplication. Selecting labeled asset is surely done
        // elsewhere too.
        let Some(root) = self
            .value_dependees
            .get_mut(&RootAssetRef::without_label(path.clone()))
            .ok_or_else(|| BevyError::from(format!("Couldn't find dependency \"{path:?}\".")))?
            .take()
        else {
            return Err(format!("Dependency \"{path:?}\" was already taken.").into());
        };

        if let Some(label) = path.label() {
            root.take_labeled(label)
                .map_err(|_| format!("Couldn't find labeled asset \"{path:?}\".").into())
        } else {
            Ok(root)
        }
    }

    pub fn value_dependency<T: Asset>(
        &mut self,
        path: impl Into<AssetRef<'static>>,
    ) -> Result<T, BevyError> {
        let path = path.into();

        let value = self.erased_value_dependency(path.clone())?;

        match value.downcast::<T>() {
            Ok(value) => Ok(value.take()),
            // XXX TODO: Don't panic.
            Err(value) => panic!(
                "Should have made type {}, actually made type {}. Path: {path:?}",
                type_name::<T>(),
                value.asset_type_name(),
            ),
        }
    }

    pub fn load_handle<T: Asset>(&self, path: impl Into<AssetRef<'static>>) -> Handle<T> {
        match self.dependency_loading {
            DependencyLoading::Yes => self.asset_server.load(path),
            DependencyLoading::No => self
                .asset_server
                .get_or_create_path_handle(path.into(), None),
        }
    }

    pub async fn finish<A: Asset>(self, asset: A) -> BassetActionOutput {
        let loaded_asset =
            LoadedAsset::new_with_dependencies(self.asset_server.type_registry(), asset);

        let erased_asset = ErasedLoadedAsset::from(loaded_asset);

        // XXX TODO: Decide if dependency loading should be done here. Could
        // be higher?
        load_dependencies(&erased_asset, self.asset_server, self.dependency_loading);

        if let Some(action_source) = self.action_source
            && let Some((saver, settings)) = action_source.saver(&erased_asset)
        {
            let saved = save_standalone_asset(
                &erased_asset,
                self.path.clone(),
                saver,
                settings,
                self.asset_server,
            )
            .await
            .expect("XXX TODO");

            BassetActionOutput {
                asset: ValueOrSaved::Saved(saved),
            }
        } else {
            // XXX TODO: Decide if we allow assets without a saver and how they
            // relate to `BassetActionFunction::cacheable`.
            //
            // Supporting uncached/unpublished actions (either through choice or
            // lack of a saver) is fine in development mode (although it does
            // slightly complicate dependency walking). It's not currently
            // supported by publishing, but could be. And there are valid use
            // cases for cheap actions that aren't worth caching/publishing, or
            // are more space efficient without it (e.g. runtime mesh merging for
            // character/ costume variants). But is it worth the extra
            // complication, at least for an early version? And could be a footgun
            // for users.
            panic!(
                "No saver for type {}, {}",
                erased_asset.asset_type_name(),
                self.path
            );

            // BassetActionOutput {
            //     asset: ValueOrSaved::Value(erased_asset),
            //     action_value_dependees: self.action_dependees,
            // }
        }
    }

    // XXX TODO: Document why this is useful.
    // XXX TODO: Try to avoid making this generic on the saver?
    // XXX TODO: Return type is `BevyError`, not the saver's error. Check that's right.
    pub async fn finish_saved<S: AssetSaver>(
        self,
        asset: S::Asset,
        saver: S,
        saver_settings: &S::Settings,
    ) -> Result<BassetActionOutput, BevyError> {
        let asset = ErasedLoadedAsset::from(LoadedAsset::new_with_dependencies(
            self.asset_server.type_registry(),
            asset,
        ));

        // XXX TODO: Decide if dependency loading should be done here. Could
        // be higher? See also `finish`.
        //
        // XXX TODO: Is this correct? We loading the handles of the asset to be saved,
        // not the asset that's actually loaded.
        //
        // XXX TODO: Avoid duplication. Dependency walking is also done in
        // `save_standalone_asset`.
        load_dependencies(&asset, self.asset_server, self.dependency_loading);

        let saved = save_standalone_asset(
            &asset,
            self.path.clone(), // XXX TODO: Avoid clone?
            &ErasedUniAssetSaver(saver),
            saver_settings,
            self.asset_server,
        )
        .await?;

        Ok(BassetActionOutput {
            asset: ValueOrSaved::Saved(saved),
        })
    }
}

impl Drop for ApplyContext<'_> {
    fn drop(&mut self) {
        // XXX TODO: Decide how to warn about unused dependencies. We definitely want
        // the option to warn in some way, but how does the user ask for and
        // receive the warning?
        for (k, v) in self.value_dependees.iter() {
            if v.is_some() {
                tracing::warn!("{:?}: Unused dependency {k:?}", &self.path);
            }
        }
    }
}

// XXX TODO: Move this to a utility file?
fn load_dependencies(
    asset: &ErasedLoadedAsset,
    asset_server: &AssetServer,
    dependency_loading: DependencyLoading,
) {
    if dependency_loading == DependencyLoading::No {
        return;
    }

    // We don't want to load our own subassets, so make a list to check against.
    // XXX TODO: Inefficient and annoying. Reconsider.
    // XXX TODO: Actually... can we just early out if the handle's load status
    // is loaded? What is the status of our sub-assets at this point?
    let subasset_handles = asset
        .labeled_assets
        .iter()
        .map(|labeled_asset| labeled_asset.handle.clone())
        .collect::<Vec<_>>();

    asset.visit_dependencies(asset_server.type_registry(), &mut |dependency| {
        match dependency {
            AssetDependency::Id(_) => panic!("XXX TODO: Not supported"),
            AssetDependency::Path(_) => (),
            AssetDependency::Handle(handle) => {
                if !subasset_handles.contains(&handle)
                    && let Some(path) = handle.path()
                {
                    // XXX TODO: Review if there's a better way to load directly from
                    // a handle. Also check if this correctly early outs when the asset is loaded.
                    let _ = asset_server
                        .load_builder()
                        .load_erased(handle.type_id(), path.clone());
                }
            }
        }
    });
}

pub struct DependenciesResolveContext<'a>(pub &'a AssetServer);

pub trait LazyActionDependencies: Send + Sync {
    // XXX TODO: Review error type.
    fn resolve<'a>(
        // XXX TODO: Should this be `&'a self` or `Box<Self>`? Box is conceptually
        // more correct but forces an allocation.
        self: Box<Self>,
        context: &'a DependenciesResolveContext<'a>,
    ) -> BoxedFuture<'a, Result<ActionDependencies, BevyError>>;
}

pub enum LatentActionDependencies {
    // XXX TODO: Review `Eager` and `Lazy` names. Don't feel like they really
    // communicate the role of each type.
    Eager(ActionDependencies),
    Lazy(Box<dyn LazyActionDependencies>),
}

impl LatentActionDependencies {
    // XXX TODO: `pub` or `pub(crate)`?
    pub(crate) async fn resolve<'a>(
        self,
        context: &'a DependenciesResolveContext<'a>,
    ) -> Result<ActionDependencies, BevyError> {
        match self {
            Self::Eager(eager) => Ok(eager.clone()), // XXX TODO: Avoid clone?
            Self::Lazy(lazy) => lazy.resolve(context).await,
        }
    }

    pub fn none() -> Self {
        ActionDependencies::none().into()
    }
}

impl From<ActionDependencies> for LatentActionDependencies {
    fn from(value: ActionDependencies) -> Self {
        Self::Eager(value)
    }
}

impl<T: Into<LoaderDependency>> FromIterator<T> for LatentActionDependencies {
    fn from_iter<I: IntoIterator<Item = T>>(iter: I) -> Self {
        ActionDependencies::from_iter(iter).into()
    }
}

// XXX TODO: Review. Added as a convenience - it means actions returning
// dependencies don't have to explicitly clone a reference. But could be a
// performance footgun if used when the by-value version is more appropriate.
impl From<&AssetRef<'static>> for LatentActionDependencies {
    fn from(value: &AssetRef<'static>) -> Self {
        ActionDependencies::from(value).into()
    }
}

/// XXX TODO: Document.
// XXX TODO: Review structure.
#[derive(Clone)]
pub struct ActionDependencies(
    // XXX TODO: Performance review. Could return references but that might
    // be too restrictive.
    Vec<LoaderDependency>,
);

impl ActionDependencies {
    pub fn none() -> Self {
        Self(Vec::default())
    }
}

// XXX TODO: Review. Added as a convenience for actions that have a single
// dependency.
impl From<AssetRef<'static>> for ActionDependencies {
    fn from(value: AssetRef<'static>) -> Self {
        Self(vec![LoaderDependency::Action(RootAssetRef::without_label(
            value,
        ))])
    }
}

// XXX TODO: Review. Added as a convenience - it means actions returning
// dependencies don't have to explicitly clone a reference. But could be a
// performance footgun if used when the by-value version is more appropriate.
impl From<&AssetRef<'static>> for ActionDependencies {
    fn from(value: &AssetRef<'static>) -> Self {
        Self::from(value.clone())
    }
}

impl<T: Into<LoaderDependency>> FromIterator<T> for ActionDependencies {
    fn from_iter<I: IntoIterator<Item = T>>(iter: I) -> Self {
        Self(iter.into_iter().map(Into::into).collect())
    }
}

// XXX TODO: Review `Debug` bound.
#[reflect_trait]
pub trait BassetAction: Any + Send + Sync + 'static + Reflect + Debug {
    /// XXX TODO: Proper error type?
    ///
    /// XXX TODO: Review where else we should be using this.
    fn validate(&self) -> Result<(), String> {
        Ok(())
    }

    /// XXX TODO: Should this be a string or just bytes? String might be nice
    /// for debugging if the string has human readable parts.
    ///
    /// XXX TODO: Maybe this should be an array of strings for convenience?
    /// Consider if something wants to include another crate's version as a
    /// dependency.
    ///
    /// XXX TODO: `str` or `String`? What happens if something wants to
    /// calculate the string at runtime.
    ///
    /// XXX TODO: Would some kind of semantic versioning be useful? Consider
    /// something like a quality improvement that's backwards compatible and
    /// isn't important enough to invalidate previously published assets.
    fn version(&self) -> &str;

    /// XXX TODO: Should this go here or on `BassetActionFunction`? Having it
    /// here is convenient since we don't have to look up the function first.
    /// But that also means the function's value can't influence the schema
    /// (e.g. exposing some external setting or using the type registry). Also
    /// means we're compiling it into builds without processing.
    fn env<'a>(&'a self) -> EnvironmentSchema<'a> {
        EnvironmentSchema(&[])
    }

    // XXX TODO: Should this go here or on `BassetActionFunction`? See also
    // comment on `Self::env`.
    fn dependencies(&self) -> LatentActionDependencies;
}

/// Convenience macro for implementing `BassetAction::version`.
///
/// ```
/// struct MyAction;
///
/// impl BassetAction for MyAction {
///     basset_action_version!("123")
/// }
/// ```
///
/// If called with the identifier `crate` instead of a string, the version will
/// be the full crate version (`env!("CARGO_PKG_VERSION")`).
///
/// ```
/// struct MyAction;
///
/// impl BassetAction for MyAction {
///     basset_action_version!(crate)
/// }
/// ```
#[macro_export]
macro_rules! basset_action_version {
    ($str:literal) => {
        fn version(&self) -> &str {
            $str
        }
    };

    (crate) => {
        fn version(&self) -> &str {
            // XXX TODO: Are we allowed to depend on cargo here? There's nothing
            // to stop other build systems defining the same env var, but it is
            // annoying. Maybe the practical option all the same.
            env!("CARGO_PKG_VERSION")
        }
    };
}

// XXX TODO: Document? See bevy_reflect where it does `impl TypePath for dyn Enemy`.
impl TypePath for dyn BassetAction {
    fn type_path() -> &'static str {
        "dyn bevy_asset::basset::BassetAction"
    }

    fn short_type_path() -> &'static str {
        "dyn BassetAction"
    }
}

impl<T: BassetAction> From<T> for AssetRef<'static> {
    fn from(value: T) -> Self {
        AssetRef::new(value)
    }
}

// XXX TODO: Decide if member should be pub?
#[derive(Clone)]
pub struct ErasedBassetAction(pub Arc<dyn BassetAction>);

impl ErasedBassetAction {
    pub fn new(action: Arc<dyn BassetAction>) -> Self {
        Self(action)
    }

    pub fn type_path(&self) -> &'static str {
        // We assume that `get_represented_type_info` is available. This is
        // checked in `DevelopmentActionSourceSettings::with_action`.
        (*self.0)
            .get_represented_type_info()
            .map(TypeInfo::type_path)
            .unwrap_or("ERROR") // XXX TODO: What should this do?
    }

    pub fn validate(&self) -> Result<(), String> {
        self.0.validate()
    }

    pub fn version(&self) -> &str {
        self.0.version()
    }

    fn env<'a>(&'a self) -> EnvironmentSchema<'a> {
        self.0.env()
    }

    // XXX TODO: Decide name - "dependees/dependencies".
    fn dependencies(&self) -> LatentActionDependencies {
        self.0.dependencies()
    }

    fn downcast<'a, T: BassetAction>(&'a self) -> Option<&'a T> {
        (&*self.0 as &dyn Any).downcast_ref::<T>()
    }
}

impl Hash for ErasedBassetAction {
    fn hash<H: Hasher>(&self, state: &mut H) {
        // We assume that `reflect_hash` is available. This is checked in
        // `DevelopmentActionSourceSettings::with_action`.
        state.write_u64((*self.0).reflect_hash().unwrap_or_default());
    }
}

impl PartialEq for ErasedBassetAction {
    fn eq(&self, other: &Self) -> bool {
        // We assume that `reflect_partial_eq` is available. This is checked in
        // `DevelopmentActionSourceSettings::with_action`.
        (*self.0).reflect_partial_eq(&*other.0) == Some(true)
    }
}

impl Eq for ErasedBassetAction {}

impl Debug for ErasedBassetAction {
    fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
        self.0.fmt(f)
    }
}

pub enum ValueOrSaved {
    Value(ErasedLoadedAsset),
    Saved(StandaloneAssetData),
}

// XXX TODO: This struct no longer needed? Just becomes ValueOrSaved enum?
pub struct BassetActionOutput {
    pub asset: ValueOrSaved,
}

#[derive(Copy, Clone, PartialEq, Eq, Debug)]
pub enum EnvironmentRequiredKey {
    No,
    Yes,
}

pub struct EnvironmentSchemaKey<'a> {
    pub name: &'a str,
    pub required: EnvironmentRequiredKey,
}

pub struct EnvironmentSchema<'a>(pub &'a [EnvironmentSchemaKey<'a>]);

// XXX TODO: Per-action environments are likely to be small, so maybe a `Vec`
// or pairs is a better choice.
//
// XXX TODO: Consider using `dyn Reflect` or `dyn Any` instead of string values.
#[derive(Default)]
pub struct Environment<'a>(pub HashMap<&'a str, &'a str>);

impl Environment<'_> {
    pub fn get(&self, key: &str) -> Option<&str> {
        // XXX TODO: Isn't there a cleaner alternative to `map`?
        self.0.get(key).copied()
    }
}

impl Hash for Environment<'_> {
    fn hash<H: Hasher>(&self, state: &mut H) {
        // XXX TODO: Is the early out worth it?
        if self.0.is_empty() {
            return;
        }

        // Sort the filtered environment for consistency.
        //
        // XXX TODO: Is there a way we can shift this earlier? Maybe the
        // environments could be pre-calculated when the action source starts
        // up? So if we have a list of all possible actions and the environment
        // then we can pre-calculate a per-action environment and hash. Probably
        // not worth the complexity though.
        //
        // XXX TODO: Another option is to hash the individual elements then
        // sort and hash the list? Probably faster, and hash-of-sorted-hashes
        // pops up elsewhere, like `ActionCacheKey::new`.
        let mut sorted = self.0.iter().collect::<Vec<_>>();
        sorted.sort_unstable_by(|(lk, lv), (rk, rv)| lk.cmp(rk).then_with(|| lv.cmp(rv)));

        Hash::hash(&sorted.len(), state);

        for (k, v) in sorted {
            Hash::hash(k, state);
            Hash::hash(v, state);
        }
    }
}

// TODO: Improve errors.
#[derive(PartialEq, Eq, Debug)]
pub enum EnvironmentSetError {
    EmptyKey,
    DuplicateKey,
}

#[derive(Debug)]
pub enum EnvironmentFilterError {
    // XXX TODO: We're storing the action, but the env actually comes from the
    // action function. Review and consider changing - maybe the action should
    // be the authority?
    MissingRequiredKey {
        action: &'static str,
        keys: Vec<String>,
    },
}

// XXX TODO: Reconsider name?
#[derive(Default, PartialEq, Eq, Debug)]
pub struct FullEnvironment(HashMap<String, String>);

impl FullEnvironment {
    pub fn new(
        iter: impl IntoIterator<Item = (impl Into<String>, impl Into<String>)>,
    ) -> Result<Self, EnvironmentSetError> {
        // XXX TODO: Process all items and accumulate multiple errors rather than
        // bailing at the first.

        let mut env = Self::default();

        for (key, value) in iter
            .into_iter()
            .map(|(key, value)| (key.into(), value.into()))
        {
            if key.is_empty() {
                return Err(EnvironmentSetError::EmptyKey);
            }

            match env.0.entry(key) {
                Entry::Occupied(_) => return Err(EnvironmentSetError::DuplicateKey),
                Entry::Vacant(entry) => {
                    entry.insert(value);
                }
            }
        }

        Ok(env)
    }

    pub fn get(&self, key: &str) -> Option<&str> {
        self.0.get(key).map(String::as_str)
    }

    // XXX TODO: Should this take the full action? Kinda annoying, but convenient
    // and allows the `MissingRequiredKey` error to include the action name.
    fn filter<'a>(
        &'a self,
        action: &'a ErasedBassetAction,
    ) -> Result<Environment<'a>, EnvironmentFilterError> {
        let schema = action.env();

        // XXX TODO: Is the early out worth it?
        if schema.0.is_empty() {
            return Ok(Environment::<'a>::default());
        }

        let mut result = Environment::<'a>::default();
        let mut missing = Vec::<String>::new();

        for key in schema.0 {
            if let Some(value) = self.0.get(key.name) {
                result.0.insert(key.name, value);
            } else if key.required == EnvironmentRequiredKey::Yes {
                missing.push(key.name.into());
            }
        }

        if missing.is_empty() {
            Ok(result)
        } else {
            Err(EnvironmentFilterError::MissingRequiredKey {
                action: action.type_path(),
                keys: missing,
            })
        }
    }
}

/// XXX TODO: Document.
///
/// An action that takes a parameter struct of a known type and returns an
/// `ErasedLoadedAsset`.
// XXX TODO: Check if we should be bounding on `TypePath`.
pub trait BassetActionFunction: TypePath + Send + Sync + 'static {
    type Action: BassetAction + TypePath + Default;

    /// XXX TODO: Document.
    type Error: ExtractActionApplyError;

    /// XXX TODO: Document.
    /// XXX TODO: Reconsider returning `ErasedLoadedAsset`. Currently the return
    /// value is required to go through `ApplyContext::finish`, but that can be
    /// sidestepped by constructing the `ErasedLoadedAsset` directly. Or maybe
    /// `ApplyContext::finish` should be reconsidered?
    fn apply(
        &self,
        context: ApplyContext<'_>,
        action: &Self::Action,
    ) -> impl ConditionalSendFuture<Output = Result<BassetActionOutput, Self::Error>>;

    /// XXX TODO: Consider name. It implies publishable as well?
    /// XXX TODO: Should this be on `BassetActionFunction` or `BassetAction`?
    fn cacheable(&self) -> bool {
        true
    }
}

pub trait ErasedBassetActionFunction: Send + Sync + 'static {
    fn apply<'a>(
        &'a self,
        context: ApplyContext<'a>,
        action: &'a RootAssetRef,
    ) -> BoxedFuture<'a, Result<BassetActionOutput, AssetLoadError>>;

    fn cacheable(&self) -> bool;

    fn type_path(&self) -> &'static str;
}

impl<T> ErasedBassetActionFunction for T
where
    T: BassetActionFunction,
{
    fn apply<'a>(
        &'a self,
        context: ApplyContext<'a>,
        action: &'a RootAssetRef,
    ) -> BoxedFuture<'a, Result<BassetActionOutput, AssetLoadError>> {
        Box::pin(async move {
            let typed_action = (&*action.action().0 as &dyn Any)
                .downcast_ref::<T::Action>()
                .expect("XXX TODO");

            T::apply(self, context, typed_action)
                .await
                .map_err(|err| ExtractActionApplyError::extract(err, action.clone()))
        })
    }

    fn cacheable(&self) -> bool {
        BassetActionFunction::cacheable(self)
    }

    fn type_path(&self) -> &'static str {
        T::type_path()
    }
}

// Trait for handling errors in `BassetAction::apply`. This allows actions to
// return a specific `AssetLoadError` or a more general `BevyError`. The
// `BevyError` will be turned into `AssetLoadError::ActionApplyError`.
pub trait ExtractActionApplyError {
    fn extract(self, action: RootAssetRef) -> AssetLoadError;
}

impl ExtractActionApplyError for BevyError {
    fn extract(self, action: RootAssetRef) -> AssetLoadError {
        AssetLoadError::ActionApplyError(ActionApplyError {
            action,
            error: self.into(),
        })
    }
}

impl ExtractActionApplyError for AssetLoadError {
    fn extract(self, _action: RootAssetRef) -> AssetLoadError {
        self
    }
}

#[derive(Error, Debug, Clone)]
#[error("Failed to apply action '{action}': {error}")]
pub struct ActionApplyError {
    // XXX TODO: Should this be `AssetRef` or `RootAssetRef`?
    pub action: RootAssetRef,
    pub error: Arc<BevyError>,
}

impl ActionApplyError {
    pub fn action(&self) -> &RootAssetRef {
        &self.action
    }

    pub fn error(&self) -> &BevyError {
        &self.error
    }
}

pub struct DevelopmentActionSourceSettings {
    file_cache_path: Option<PathBuf>,
    validate_action_cache: bool,
    // XXX TODO: Better to use `TypeId` or type name?
    action_type_path_to_action_function: HashMap<&'static str, Box<dyn ErasedBassetActionFunction>>,
    // XXX TODO: We're using type name for the asset but type path for the action?
    // Might be necessary but double check.
    asset_type_name_to_saver: HashMap<&'static str, (Box<dyn ErasedAssetSaver>, Box<dyn Settings>)>,
    default_poly_saver: Option<(Box<dyn ErasedAssetSaver>, Box<dyn Settings>)>,
    // XXX TODO: Review how we decide the environment. Having it here is
    // convenient, but forces publishing to always use the same environment.
    // That's bad because want to support publishing to multiple targets while
    // reusing the caches.
    //
    // I'm not sure if publishing can locally override the environment - we're
    // too dependent on things calling back into the action source via
    // `ApplyContext::asset_server`, so we don't know when the override should
    // be applied. Maybe we should try decoupling processing from the asset server,
    // which might have other benefits as well. But that's difficult since we
    // rely on it for things like `Handle` allocation and loaders.
    //
    // The other route is to accept that each publishing target creates a separate
    // asset server (and thus a separate `DevelopmentActionSource`) and we find
    // a way to share the caches.
    env: FullEnvironment,
}

impl Default for DevelopmentActionSourceSettings {
    fn default() -> Self {
        let mut action_type_path_to_action_function =
            HashMap::<&'static str, Box<dyn ErasedBassetActionFunction>>::new();

        // XXX TODO: Review if we should be automatically adding `LoadPath`
        // here. Maybe should be added afterwards so it's not exposed to the
        // user. Maybe shouldn't even go in here since it could be special cased?
        // It's likely the `LoadPath` will be the most common action, so making
        // `DevelopmentActionSource::action_function` check for `LoadPath` before
        // the hash lookup might pay off.
        action_type_path_to_action_function
            .insert(LoadPath::type_path(), Box::new(LoadPathFunction));

        Self {
            file_cache_path: Default::default(),
            validate_action_cache: Default::default(),
            action_type_path_to_action_function,
            asset_type_name_to_saver: Default::default(),
            default_poly_saver: None,
            env: Default::default(),
        }
    }
}

impl DevelopmentActionSourceSettings {
    pub fn with_file_cache_path(mut self, path: PathBuf) -> Self {
        self.file_cache_path = Some(path);
        self
    }

    pub fn with_validate_action_cache(mut self, value: bool) -> Self {
        self.validate_action_cache = value;
        self
    }

    // XXX TODO: Rename since we're now taking a function rather than the action?
    // Or maybe we should make `BassetAction` have a reference to its function
    // rather than vice versa?
    pub fn with_action<T: BassetActionFunction>(mut self, action: T) -> Self {
        // XXX TODO: Error handling.
        // XXX TODO: Annoying that we're checking by instantiating the type.
        // Any other options?
        let default = T::Action::default();
        assert!(default.get_represented_type_info().is_some());
        assert!(default.reflect_partial_eq(&default).is_some());
        assert!(default.reflect_hash().is_some());

        self.action_type_path_to_action_function
            .insert(T::Action::type_path(), Box::new(action));

        self
    }

    pub fn with_saver<T: AssetSaver>(self, saver: T) -> Self {
        self.with_saver_and_settings(saver, T::Settings::default())
    }

    pub fn with_saver_and_settings<T: AssetSaver>(
        mut self,
        saver: T,
        settings: T::Settings,
    ) -> Self {
        self.asset_type_name_to_saver.insert(
            type_name::<T::Asset>(),
            (Box::new(ErasedUniAssetSaver(saver)), Box::new(settings)),
        );

        self
    }

    pub fn with_default_poly_saver<T: PolyAssetSaver>(mut self, saver: T) -> Self {
        // XXX TODO: Do we ever want custom settings?
        let settings = T::Settings::default();

        self.default_poly_saver = Some((Box::new(ErasedPolyAssetSaver(saver)), Box::new(settings)));

        self
    }

    pub fn with_env(mut self, env: FullEnvironment) -> Self {
        self.env = env;
        self
    }
}

// XXX TODO: Review if all this stuff actually needs to be shared.
#[derive(Default)]
pub struct DevelopmentActionSourceBuilder {
    settings: Arc<DevelopmentActionSourceSettings>,
}

impl DevelopmentActionSourceBuilder {
    pub fn new(settings: DevelopmentActionSourceSettings) -> Self {
        Self {
            settings: Arc::new(settings),
        }
    }
}

impl ActionSourceBuilder for DevelopmentActionSourceBuilder {
    fn build(
        &self,
        sources: Arc<AssetSources>,
        registry: TypeRegistryArc,
    ) -> Arc<dyn ActionSource> {
        Arc::new(DevelopmentActionSource::new(
            self.settings.clone(),
            sources,
            registry,
        ))
    }
}

// XXX TODO: Review if all this stuff actually needs to be shared.
//
// XXX TODO: Change `pub` to `pub(crate)` or private. Was only made pub temporarily
// to allow saving in `ApplyContext::finish`. Eventually saving should move out of
// there.
pub struct DevelopmentActionSource {
    // XXX TODO: Keeping settings is kinda annoying, but it's the only way I can
    // see to avoid cloning things like `BassetSettings::asset_type_name_to_action'.
    // See also comment on `AssetPlugin::basset_settings`.
    settings: Arc<DevelopmentActionSourceSettings>,
    dependency_graph: DependencyGraph,
    action_cache: MemoryAndFileCache<ActionCacheKey, Arc<[u8]>>,
    registry: TypeRegistryArc,
}

// XXX TODO: Does this need to be an enum?
#[derive(Error, Debug, Copy, Clone)]
pub enum MissingActionFunctionError {
    #[error("Couldn't find action \"{0}\"")]
    NotFound(&'static str),
}

impl DevelopmentActionSource {
    pub(crate) fn new(
        settings: Arc<DevelopmentActionSourceSettings>,
        sources: Arc<AssetSources>,
        registry: TypeRegistryArc,
    ) -> Self {
        let dependency_graph = DependencyGraph::new(sources);

        let action_cache = MemoryAndFileCache::new(
            "action_cache",
            settings.file_cache_path.as_ref().map(|p| p.join("action")),
            settings.validate_action_cache,
            registry.clone(),
        );

        Self {
            settings,
            dependency_graph,
            action_cache,
            registry,
        }
    }

    // XXX TODO: Clarify that this is mapping the `BassetAction` type name to action.
    pub(crate) fn action_function<'a>(
        &'a self,
        action: &ErasedBassetAction,
    ) -> Result<&'a dyn ErasedBassetActionFunction, MissingActionFunctionError> {
        let type_path = action.type_path();

        self.settings
            .action_type_path_to_action_function
            .get(type_path)
            .map(AsRef::as_ref)
            .ok_or(MissingActionFunctionError::NotFound(type_path))
    }

    pub(crate) fn saver<'a>(
        &'a self,
        asset: &ErasedLoadedAsset,
    ) -> Option<(&'a dyn ErasedAssetSaver, &'a dyn Settings)> {
        // Try to find a saver for the asset type.
        if let Some((saver, settings)) = self
            .settings
            .asset_type_name_to_saver
            .get(asset.asset_type_name())
        {
            return Some((saver.as_ref(), settings.as_ref()));
        }

        // If there's no specific saver for the type and the asset is
        // reflectable, fall back to the default saver.
        //
        // XXX TODO: We can't make this assumption. For example, `Mesh` is
        // technically reflectable but its attributes are not, so serializing
        // via reflection will silently strip them. Maybe need to explicitly
        // register a type as serializable via reflection by default.
        //
        // XXX TODO: Looking up the partial reflect is annoying as it will
        // probably be done again in the saver. Any alternatives?
        if asset.as_partial_reflect(&self.registry.read()).is_some() {
            self.settings
                .default_poly_saver
                .as_ref()
                .map(|(saver, settings)| (saver.as_ref(), settings.as_ref()))
        } else {
            None
        }
    }

    fn internal_apply<'a>(
        &'a self,
        action: &'a RootAssetRef,
        asset_server: &'a AssetServer,
        dependency_loading: DependencyLoading,
    ) -> BoxedFuture<'a, Result<BassetActionOutput, AssetLoadError>> {
        Box::pin(async move {
            let action_function = self.action_function(action.action())?;

            let env = &self.settings.env;

            let Some((action_key, action_value_dependees)) = self
                .dependency_graph
                .action_key(action, env, &DependenciesResolveContext(asset_server))
                .await
            else {
                return Err(AssetLoadError::TodoError(
                    BevyError::from("XXX TODO: Failed to get action key").into(),
                ));
            };

            if action_function.cacheable()
                && let Some(cached_standalone_asset) =
                    self.action_cache.get(&action_key, action).await
            {
                let standalone_asset =
                    read_standalone_asset(&cached_standalone_asset, &self.registry)?;

                return Ok(BassetActionOutput {
                    asset: ValueOrSaved::Saved(standalone_asset),
                });
            }

            let mut resolved_action_value_dependees =
                HashMap::<RootAssetRef, ErasedLoadedAsset>::new();
            {
                for unresolved_action_value_dependee in &action_value_dependees {
                    if let LoaderDependency::Action(unresolved_action_value_dependee) =
                        unresolved_action_value_dependee
                    {
                        // XXX TODO: Recursion of `internal_apply` should be replaced by stack.
                        let resolved_action_value_dependee = match self
                            .internal_apply(
                                unresolved_action_value_dependee,
                                asset_server,
                                dependency_loading,
                            )
                            .await?
                            .asset
                        {
                            ValueOrSaved::Value(value) => value,
                            ValueOrSaved::Saved(saved) => {
                                load_standalone_asset(
                                    &saved,
                                    asset_server,
                                    unresolved_action_value_dependee,
                                    dependency_loading,
                                )
                                .await?
                            }
                        };
                        // XXX TODO: More meaningful error?
                        // XXX TODO: Review clones.
                        resolved_action_value_dependees.insert(
                            unresolved_action_value_dependee.clone(),
                            resolved_action_value_dependee,
                        );
                    }
                }
            }

            // XXX TODO: Duplicated inside `DependencyGraph::action_key` call below.
            let filtered_env = env
                .filter(action.action())
                .map_err(|err| AssetLoadError::TodoError(Arc::new(format!("{err:?}").into())))?;

            let apply_context = ApplyContext::new(
                action.clone(),
                asset_server,
                dependency_loading,
                filtered_env,
                Some(self),
                resolved_action_value_dependees,
            );

            let output = action_function.apply(apply_context, action).await?;

            if action_function.cacheable()
                && let ValueOrSaved::Saved(asset) = &output.asset
            {
                let standalone_asset_blob = write_standalone_asset(asset, &self.registry)
                    .map_err(|e| AssetLoadError::TodoError(e.into()))?;

                // XXX TODO: Review for correctness. We calculated the action key near the top,
                // but the apply could read files that were modified since then. Should apply
                // be calculating its own action key?
                self.action_cache
                    .put(action_key, standalone_asset_blob.into(), action);
            }

            Ok(output)
        })
    }
}

impl ActionSource for DevelopmentActionSource {
    fn apply<'a>(
        &'a self,
        action: &'a RootAssetRef,
        asset_server: &'a AssetServer,
        dependency_loading: DependencyLoading,
    ) -> BoxedFuture<'a, Result<ErasedLoadedAsset, AssetLoadError>> {
        Box::pin(async move {
            let output = self
                .internal_apply(action, asset_server, dependency_loading)
                .await?;

            match output.asset {
                ValueOrSaved::Saved(asset) => {
                    Ok(
                        load_standalone_asset(&asset, asset_server, action, dependency_loading)
                            .await?,
                    )
                }
                ValueOrSaved::Value(asset) => Ok(asset),
            }
        })
    }

    // XXX TODO: Less hacky debugging
    fn dump_dependency_graph(&self) {
        info!("GRAPH DUMP\n{:?}", &self.dependency_graph);
    }

    fn publish<'a>(
        &'a self,
        input: PublishInput,
        asset_server: &'a AssetServer,
        // XXX TODO: The pack file path will need a rethink at some point. Unclear
        // where the logic will be once we start looking at multiple pack files.
        pack_path: &'a Path,
    ) -> Option<BoxedFuture<'a, Result<(), BevyError>>> {
        Some(Box::pin(async move {
            let begin_time = Instant::now();

            std::dbg!(&input);

            let mut pack = WritablePackFile::default();

            // Assets that have already been published to `pack`.
            //
            // XXX TODO: Consider removing this and checking `pack` directly?
            // Kinda depends on multithreading approaches.
            let mut done = HashSet::<PublishDependency>::new();

            // XXXX TODO: Consume rather than clone?
            let mut input_stack = input.paths.clone();

            let registry = asset_server.type_registry();

            while let Some(input_asset) = input_stack.pop() {
                // XXX TODO: Clone is annoying, but not sure it's possible to avoid
                // without doing a separate `contains` then `insert`?
                //
                // XXX TODO: Should we be checking for done here or where we add stuff to
                // the input stack? Note that the latter would mean we have to de-dupe
                // before we initialize the input stack above.
                if !done.insert(input_asset.clone()) {
                    continue;
                }

                // XXX TODO: Prettier output, don't use `Debug`.
                info!(?input_asset, "Publishing");

                match &input_asset {
                    PublishDependency::Load(action) => {
                        let output = self
                            .internal_apply(action, asset_server, DependencyLoading::No)
                            .await
                            .expect("XXX TODO");

                        match output.asset {
                            ValueOrSaved::Saved(asset) => {
                                // The output of this action can be published directly.

                                for dependency in asset.header.handle_dependees.iter() {
                                    input_stack.push(PublishDependency::Load(dependency.clone()));
                                }

                                for dependency in asset.header.value_dependees.iter() {
                                    input_stack.push(dependency.clone().into());
                                }

                                // XXX TODO: Maybe refactor this? Basically converts `StandaloneAsset`
                                // to `StagedAsset`.

                                let loader = asset_server
                                    .get_asset_loader_with_type_name(&asset.header.loader)
                                    .await?;

                                let meta_bytes = loader.serialize_meta_from_serialized_settings(
                                    asset.header.loader_settings.as_bytes(),
                                );

                                pack.actions.insert(
                                    Box::<str>::from(action.to_string()),
                                    StagedAsset {
                                        asset_bytes: asset.asset_bytes.into(),
                                        meta_bytes: Some(meta_bytes.into_boxed_slice()),
                                    },
                                );
                            }
                            ValueOrSaved::Value(asset) => {
                                // The output of this action can't be published, so publish the inputs
                                // instead.
                                //
                                // XXX TODO: Review. This choice is a bit too implicit. We should
                                // be explicitly opting in via the action itself or by asking the
                                // user.

                                let mut handle_dependees = Vec::new();

                                // XXX TODO: Avoid including sub-assets.
                                // XXX TODO: Duplicates parts of `save_standalone_asset`.
                                asset.visit_dependencies(registry, &mut |dependency| {
                                    if let Some(path) = match dependency {
                                        AssetDependency::Id(_) => {
                                            todo!(
                                                "Decide if we disallow ids. Dependency tracking requires the path."
                                            )
                                        }
                                        AssetDependency::Handle(handle) => handle.path().cloned(),
                                        AssetDependency::Path(path) => Some(path.clone()),
                                    } {
                                        handle_dependees.push(RootAssetRef::without_label(path));
                                    }
                                });

                                for dependency in handle_dependees {
                                    input_stack.push(PublishDependency::Load(dependency));
                                }

                                for dependency in asset.loader_dependencies.into_keys() {
                                    input_stack.push(dependency.clone().into());
                                }

                                let dependencies_resolve_context =
                                    DependenciesResolveContext(asset_server);

                                input_stack.extend(
                                    action
                                        .action()
                                        .dependencies()
                                        .resolve(&dependencies_resolve_context)
                                        .await
                                        .expect("XXX TODO")
                                        .0
                                        .into_iter()
                                        .map(Into::into),
                                );
                            }
                        }
                    }

                    PublishDependency::File(path) => {
                        let reader = asset_server
                            .get_source(path.source())
                            .expect("XXX TODO")
                            .reader();

                        let mut asset_bytes = Vec::new();
                        reader
                            .read(path.path_cow())
                            .await
                            .expect("XXX TODO")
                            .read_to_end(&mut asset_bytes)
                            .await
                            .expect("XXX TODO");

                        // XXX TODO: Should throw error if the error isn't `NotFound`?
                        // XXX TODO: Review if we actually want to support meta files - see also LoadPathFunction::apply.
                        let meta_bytes =
                            if let Ok(mut meta_reader) = reader.read_meta(path.path_cow()).await {
                                let mut meta_bytes = Vec::new();
                                meta_reader
                                    .read_to_end(&mut meta_bytes)
                                    .await
                                    .expect("XXX TODO");

                                Some(meta_bytes)
                            } else {
                                None
                            };

                        pack.paths.insert(
                            path.clone(),
                            StagedAsset {
                                asset_bytes: asset_bytes.into(),
                                meta_bytes: meta_bytes.map(Vec::into_boxed_slice),
                            },
                        );
                    }
                }
            }

            info!("Writing pack file {pack_path:?}");

            let file_size = write_pack_file(pack, pack_path).await;

            info!("Finished pack file {pack_path:?} ({file_size})",);

            info!(
                "Publishing finished in {:.2}s",
                begin_time.elapsed().as_secs_f32()
            );

            Ok(())
        }))
    }
}

#[derive(Debug, Clone, Reflect)]
struct BassetFileSerializable {
    // XXX TODO: Consider renaming, could get confused with "root asset" versus "sub-asset".
    // XXX TODO: What happens if the `AssetRef` has a label? Need to think through how
    // the dependencies work. Suspect it may be wrong, as we'll end up calling
    // `register_dependencies` with a sub-asset that has the root asset's dependency
    // key but not the root asset's dependencies.
    root: AssetRef<'static>,
    // TODO: Versioning?
}

// XXX TODO: Could be avoided if `LoadContext` or `AssetServer` exposed the
// type registry. Is that a step too far?
#[derive(TypePath)]
struct BassetLoader(AppTypeRegistry);

impl FromWorld for BassetLoader {
    fn from_world(world: &mut bevy_ecs::world::World) -> Self {
        // XXX TODO: Is this ok to panic?
        BassetLoader(world.resource::<AppTypeRegistry>().clone())
    }
}

impl PolyAssetLoader for BassetLoader {
    type Settings = ();
    type Error = BevyError;

    async fn load(
        &self,
        reader: &mut dyn Reader,
        _settings: &Self::Settings,
        load_context: LoadContext<'_>,
    ) -> Result<ErasedLoadedAsset, BevyError> {
        assert!(
            load_context.path().label().is_none(),
            "Paranoia. {:?}",
            load_context.path()
        );

        let mut bytes = Vec::new();
        reader.read_to_end(&mut bytes).await?;

        let basset = {
            let registry = self.0.read();

            // XXX TODO: Don't need this if we use `TypedReflectDeserializer::of`?
            // But that can panic.
            let registration = registry
                .get(TypeId::of::<BassetFileSerializable>())
                .expect("XXX TODO");

            TypedReflectDeserializer::new(registration, &registry)
                .deserialize(&mut ron::de::Deserializer::from_bytes(&bytes).expect("XXX TODO"))?
                .try_take::<BassetFileSerializable>()
                .expect("XXX TODO")
        };

        let root_without_label = RootAssetRef::without_label(basset.root.clone());

        let dependency_loading = if load_context.should_load_dependencies {
            DependencyLoading::Yes
        } else {
            DependencyLoading::No
        };

        let asset = load_context
            .asset_server()
            .basset_action_source()
            .apply(
                &root_without_label,
                load_context.asset_server(),
                dependency_loading,
            )
            .await
            .map(|mut asset| {
                // XXX TODO: See other cases of ignoring the hash.
                let hash = [0u8; 32];

                // XXX TODO: Review and justify this dependency replacement.
                asset.loader_dependencies.clear();
                asset.loader_dependencies.insert(
                    LoaderDependency::Action(RootAssetRef::without_label(basset.root.clone())),
                    hash,
                );

                asset
            })?;

        // XXX TODO: Maybe wrong. See comment on `BassetFileSerializable::root`.
        if let Some(label) = basset.root.label_cow() {
            asset
                .take_labeled(label)
                .map_err(|_| format!("Couldn't find labeled asset \"{:?}\".", basset.root).into())
        } else {
            Ok(asset)
        }
    }

    fn extensions(&self) -> &[&str] {
        &["basset"]
    }
}

// XXX TODO: Reconsider name?
#[derive(PartialEq, Eq, Copy, Clone)]
pub enum DependencyLoading {
    Yes,
    No,
}

impl DependencyLoading {
    pub fn new(value: bool) -> Self {
        if value {
            Self::Yes
        } else {
            Self::No
        }
    }

    pub fn as_bool(&self) -> bool {
        *self == Self::Yes
    }
}

// XXX TODO: Review name? Does have some similarities to `AssetSource` but not
// that much. `ActionHandler`?
//
// XXX TODO: Should be `pub`?
pub trait ActionSource: Send + Sync + 'static {
    fn apply<'a>(
        &'a self,
        // XXX TODO: Consider `RootAssetRef<'a>`?
        action: &'a RootAssetRef,
        // XXX TODO: Review and see if we can use something narrower than the
        // entire asset server.
        asset_server: &'a AssetServer,
        dependency_loading: DependencyLoading,
    ) -> BoxedFuture<'a, Result<ErasedLoadedAsset, AssetLoadError>>;

    // XXX TODO: Less hacky debugging.
    fn dump_dependency_graph(&self) {
        // XXX TODO?
        tracing::error!("dump_dependency_graph not implemented");
    }

    // XXX TODO: This shouldn't be here - `DevelopmentActionSource` is the only
    // source that can actually publish. Also don't like publishing being too
    // bound to the source, although that may be necessary if it wants to fast-path
    // by copying directly out of the cache. See if we can expose this in a
    // different way and what can be factored out.
    fn publish<'a>(
        &'a self,
        _input: PublishInput,
        _asset_server: &'a AssetServer,
        _pack_path: &'a Path,
    ) -> Option<BoxedFuture<'a, Result<(), BevyError>>> // XXX TODO: More specific error type?
    {
        todo!("XXX TODO: What should this do by default?")
    }
}

pub trait ActionSourceBuilder: Send + Sync + 'static {
    // XXX TODO: Should this return `Arc` or `Box`?
    fn build(&self, sources: Arc<AssetSources>, registry: TypeRegistryArc)
        -> Arc<dyn ActionSource>;
}

// XXX TODO: Review use cases.
async fn try_load_path_action(
    action: &RootAssetRef,
    asset_server: &AssetServer,
    dependency_loading: DependencyLoading,
    env: &FullEnvironment,
) -> Result<Option<ErasedLoadedAsset>, AssetLoadError> {
    // XXX TODO: Check if there's a better way to handle this.
    if let Some(load_path_action) = action.action().downcast::<LoadPath>() {
        // XXX TODO: Currently `LoadPath` never needs the environment. Should we try
        // and optimize for this?
        let action_env = env
            .filter(action.action())
            .map_err(|err| AssetLoadError::TodoError(Arc::new(format!("{err:?}").into())))?;

        // XXX TODO: Support value dependencies. See also parameter to `BassetActionFunction::apply` below.
        match load_path_action.dependencies() {
            LatentActionDependencies::Eager(dependencies) => assert!(dependencies.0.is_empty()),
            LatentActionDependencies::Lazy(_) => todo!(),
        };

        match BassetActionFunction::apply(
            &LoadPathFunction,
            ApplyContext::new(
                RootAssetRef::new(load_path_action.clone()),
                asset_server,
                dependency_loading,
                action_env,
                None,
                HashMap::default(), // XXX TODO: Support value dependencies. See also assert above.
            ),
            load_path_action,
        )
        .await?
        .asset
        {
            ValueOrSaved::Value(asset) => Ok(Some(asset)),
            ValueOrSaved::Saved(_) => {
                todo!("XXX TODO: Should never happen.")
            }
        }
    } else {
        Ok(None)
    }
}

// XXX TODO: Still needed?
#[expect(unused, reason = "XXX TODO")]
pub(crate) struct MinimalActionSourceBuilder;

impl ActionSourceBuilder for MinimalActionSourceBuilder {
    fn build(
        &self,
        _sources: Arc<AssetSources>,
        _registry: TypeRegistryArc,
    ) -> Arc<dyn ActionSource> {
        Arc::new(MinimalActionSource::default())
    }
}

// XXX TODO: Review use cases. Is useful if tests can support `load_with_settings`,
// which means supporting the `LoadPath` action.
// XXX TODO: Initialize environment?
#[derive(Default)]
pub(crate) struct MinimalActionSource {
    env: FullEnvironment,
}

impl ActionSource for MinimalActionSource {
    fn apply<'a>(
        &'a self,
        action: &'a RootAssetRef,
        // XXX TODO: Review and see if we can use something narrower than the
        // entire asset server.
        asset_server: &'a AssetServer,
        dependency_loading: DependencyLoading,
    ) -> BoxedFuture<'a, Result<ErasedLoadedAsset, AssetLoadError>> {
        Box::pin(async move {
            if let Some(output) =
                try_load_path_action(action, asset_server, dependency_loading, &self.env).await?
            {
                Ok(output)
            } else {
                // XXX TODO: More appropriate error? "Not found" is misleading - maybe "not supported"?
                Err(MissingActionFunctionError::NotFound(action.action().type_path()).into())
            }
        })
    }
}

pub struct PublishedActionSourceBuilder {
    pub pack_file: Arc<ReadablePackFile>,
}

impl PublishedActionSourceBuilder {
    pub fn new(pack_file: Arc<ReadablePackFile>) -> Self {
        Self { pack_file }
    }
}

impl ActionSourceBuilder for PublishedActionSourceBuilder {
    fn build(
        &self,
        _sources: Arc<AssetSources>,
        _registry: TypeRegistryArc,
    ) -> Arc<dyn ActionSource> {
        Arc::new(PublishedActionSource {
            pack_file: self.pack_file.clone(),
            // XXX TODO: Initialize environment?
            env: FullEnvironment::default(),
        })
    }
}

struct PublishedActionSource {
    pack_file: Arc<ReadablePackFile>,
    env: FullEnvironment,
}

impl ActionSource for PublishedActionSource {
    fn apply<'a>(
        &'a self,
        action: &'a RootAssetRef,
        asset_server: &'a AssetServer,
        dependency_loading: DependencyLoading,
    ) -> BoxedFuture<'a, Result<ErasedLoadedAsset, AssetLoadError>> {
        Box::pin(async move {
            // Early out if we've got a load path action. They're guaranteed to
            // not be published - only the file they're loading and the loader
            // dependencies are published.
            //
            // XXX TODO: Review decision to special case load path actions.
            // If we support more actions in published mode then it could be
            // made generic.
            if let Some(from_load_path_action) =
                try_load_path_action(action, asset_server, dependency_loading, &self.env).await?
            {
                Ok(from_load_path_action)
            } else if let Ok(readers) = self.pack_file.action(
                // XXX TODO: Review if we should be treating these strings as
                // reliable paths. Maybe want a distinct type for safety at least?
                &action.to_string(),
            ) {
                load_from_pack_file(action, asset_server, dependency_loading, readers).await
            } else {
                Err(AssetReaderError::NotFound(action.to_string().into()).into())
            }
        })
    }
}

// XXX TODO: Where should this go? Don't like putting it in `ReadablePackFile`,
// so maybe this standalone function is fine.
async fn load_from_pack_file(
    action: &RootAssetRef,
    asset_server: &AssetServer,
    dependency_loading: DependencyLoading,
    mut readers: MetaAndAssetReader,
) -> Result<ErasedLoadedAsset, AssetLoadError> {
    // XXX TODO: Review this logic. Maybe consider having separate storage
    // for actions so it's clear that a meta is required. Also a
    // possibility that we don't need the full meta for actions,
    // just the loader name?
    let Some(mut meta_reader) = readers.meta else {
        return Err(AssetLoadError::TodoError(Arc::new(
            "Actions require a meta. XXX TODO: Improve".into(),
        )));
    };

    let mut meta_bytes = Vec::<u8>::new();
    meta_reader
        .read_to_end(&mut meta_bytes)
        .await
        .map_err(AssetReaderError::from)?;

    let minimal_meta = ron::de::from_bytes::<AssetMetaMinimal>(&meta_bytes).expect("XXX TODO");

    let loader_name = match &minimal_meta.asset {
        AssetActionMinimal::Load { loader } => loader.as_str(),
        _ => todo!("XXX TODO"),
    };

    // XXX TODO: The code to find the loader is duplicated in
    // `load_standalone_asset`. Refactor?
    let loader = asset_server
        .get_asset_loader_with_type_name(loader_name)
        .await
        .expect("XXX TODO");

    let meta = loader.deserialize_meta(&meta_bytes).expect("XXX TODO");

    internal_load_with_settings_loader_and_reader(
        asset_server,
        action.clone(),
        meta.loader_settings().expect("XXX TODO"),
        &*loader,
        &mut readers.asset,
        dependency_loading,
    )
    .await
}

// XXX TODO: Review where this is used and what could be refactored.
pub(crate) async fn internal_load_with_settings_loader_and_reader(
    asset_server: &AssetServer,
    // XXX TODO: Maybe should be by ref?
    asset_path: RootAssetRef,
    settings: &dyn Settings,
    loader: &dyn ErasedAssetLoader,
    reader: &mut dyn Reader,
    dependency_loading: DependencyLoading,
) -> Result<ErasedLoadedAsset, AssetLoadError> {
    // XXX TODO: Review.
    let populate_hashes = false;

    let load_context = LoadContext::new(
        asset_server,
        asset_path.clone(),
        dependency_loading.as_bool(),
        populate_hashes,
    );
    let load = AssertUnwindSafe(loader.load(reader, settings, load_context)).catch_unwind();
    #[cfg(feature = "trace")]
    let load = {
        use tracing::Instrument;

        let span = tracing::info_span!(
            "asset loading",
            loader = loader.type_path(),
            asset = asset_path.to_string()
        );
        load.instrument(span)
    };
    load.await
        .map_err(|_| AssetLoadError::AssetLoaderPanic {
            path: asset_path.clone().into(),
            loader_name: loader.type_path(),
        })?
        .map_err(|e| {
            AssetLoadError::AssetLoaderError(AssetLoaderError::new(
                asset_path.into(),
                loader.type_path(),
                e.into(),
            ))
        })
}

pub mod action {
    use super::*;
    use alloc::string::String;

    #[derive(Reflect, Default, Clone, Hash, PartialEq, Debug)]
    #[reflect(BassetAction, Hash, PartialEq)]
    pub struct LoadPath {
        pub path: RootAssetPath<'static>,
        // XXX TODO: Currently the settings are simply serialized RON, which means we're
        // going to get duplication due to being non-canonical. Ideally it would
        // be a `Box<dyn Settings>`, but serializing that will be a challenge.
        // Making `Settings` be `Reflect` is one option, but that's a fairly disruptive
        // change.
        #[reflect(default)]
        pub loader_settings: Option<String>,
        // XXX TODO: Consider this? Might be useful to explicitly choose a loader
        // rather than relying on extension/type. But have to be careful around
        // how dependency/action keys are calculated.
        //loader_name: Option<String>,
    }

    impl BassetAction for LoadPath {
        fn validate(&self) -> Result<(), String> {
            if self.path.path().as_os_str().is_empty() {
                // XXX TODO: Change message? This was copy and pasted from
                // `AssetServer::load_with_meta_transform` so doesn't quite fit here.
                Err("Attempted to load an asset with an empty path!".to_string())
            } else {
                Ok(())
            }
        }

        // XXX TODO: Should this version incorporate `AssetLoader` versions?
        basset_action_version!(crate);

        fn dependencies(&self) -> LatentActionDependencies {
            // let loader = context
            //     .0
            //     .read_loaders()
            //     .find(None, &self.0.path.clone().into())
            //     .ok_or_else(|| "XXX TODO".into())?; // XXX TODO: Try to avoid clone.

            tracing::error!("XXX TODO: LoadPath::dependencies not implemented");

            LatentActionDependencies::none()
        }
    }

    impl LoadPath {
        pub fn new(path: impl Into<RootAssetPath<'static>>) -> Self {
            Self {
                path: path.into(),
                loader_settings: None,
            }
        }

        pub fn with_settings<S: Settings + Serialize + Default>(self, settings: S) -> Self {
            Self {
                loader_settings: Some(ron::ser::to_string(&settings).expect("XXX TODO")),
                ..self
            }
        }

        // Returns the path if the action can be represented by that path alone.
        //
        // XXX TODO: Expand on this a bit. Add round-trip test.
        //
        // XXX TODO: Could be just `as_path` or `to_path`? Arguably more correct
        // but doesn't make fallibility clear.
        pub fn minimal(&self) -> Option<RootAssetPath<'static>> {
            if self.loader_settings.is_none() {
                // XXX TODO: Review. Not sure if this level of paranoia is worth
                // it assuming we have test coverage.
                debug_assert!(*self == LoadPath::new(self.path.clone()));

                Some(self.path.clone())
            } else {
                None
            }
        }
    }

    #[derive(TypePath)]
    pub struct LoadPathFunction;

    impl BassetActionFunction for LoadPathFunction {
        type Action = LoadPath;
        type Error = AssetLoadError;

        async fn apply(
            &self,
            context: ApplyContext<'_>,
            action: &Self::Action,
        ) -> Result<BassetActionOutput, Self::Error> {
            let asset_server = context.asset_server();
            let dependency_loading = context.dependency_loading();
            let asset = internal_apply_load_path(action, asset_server, dependency_loading).await?;

            Ok(BassetActionOutput {
                asset: ValueOrSaved::Value(asset),
            })
        }

        fn cacheable(&self) -> bool {
            false
        }
    }

    async fn internal_apply_load_path(
        action: &LoadPath,
        asset_server: &AssetServer,
        dependency_loading: DependencyLoading,
    ) -> Result<ErasedLoadedAsset, <LoadPathFunction as BassetActionFunction>::Error> {
        let full_path = AssetPath::from(action.path.clone());
        let (meta, loader, mut reader) = asset_server
            .get_meta_loader_and_reader(&full_path, None)
            .await?;
        let settings_box;
        let settings = if let Some(override_settings) = &action.loader_settings {
            settings_box = loader
                .deserialize_settings(override_settings.as_bytes())
                .map_err(|err| AssetLoadError::DeserializeMeta {
                    path: action.path.clone().into(),
                    error: err.into(),
                })?;

            &*settings_box
        } else {
            // XXX TODO: If we didn't override the settings then we're now dependent
            // on the meta's settings. These aren't currently expressed in the dependency
            // key or dependency graph. Decide if we make this happen or drop support
            // for metas.
            meta.loader_settings()
                .expect("XXX TODO: Sensible error message. We only support AssetAction::Load.")
        };
        let asset = internal_load_with_settings_loader_and_reader(
            asset_server,
            // XXX TODO: Review. Makes an ugly assumption that we're reconstructing
            // the same value as `ApplyContext::path`. But I also don't want to
            // expose `ApplyContext::path` to all actions. Maybe this code should
            // move into `ApplyContext`? It's already doing similar loader related
            // stuff in `finish_saved`.
            RootAssetRef::new((*action).clone()),
            settings,
            &*loader,
            &mut reader,
            dependency_loading,
        )
        .await?;
        Ok(asset)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn environment() {
        assert_eq!(
            FullEnvironment::new([("", "empty")]),
            Err(EnvironmentSetError::EmptyKey)
        );

        assert_eq!(
            FullEnvironment::new([("k1", "v1")]).unwrap().get("k1"),
            Some("v1")
        );

        assert_eq!(
            FullEnvironment::new([("k1", "v1"), ("k1", "dupe")]),
            Err(EnvironmentSetError::DuplicateKey)
        );

        let e = FullEnvironment::new([("k1", "v1"), ("k2", "v2")]).unwrap();

        assert_eq!(e.get("k1"), Some("v1"));
        assert_eq!(e.get("k2"), Some("v2"));
    }
}
