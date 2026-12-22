#if MIN_VERSION_ghc(9,0,0)
#define UNIQ_FM UniqFM Name [Fuse]
#define FMAP_SND fmap snd $
#else
#define UNIQ_FM UniqFM [Fuse]
#define FMAP_SND
#endif

#if MIN_VERSION_ghc(9,2,0)
#define ALT_CONSTR(x,y,z) Alt (x) y z
#else
#define ALT_CONSTR(x,y,z) (x, y, z)
#endif

-- Keyed by 'OccName' string rather than by 'Name'/'Unique'. A top-level Id's
-- Unique -- and even its 'NameSort' -- is not guaranteed to survive the
-- Core-to-core passes while OccName stays the same.
#define FUSE_CHANGES_FM Map.Map String FuseChanges
