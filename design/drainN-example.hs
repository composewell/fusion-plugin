lvl_smzj
  = \ ds eta_X1 ->
      case ds of { Tuple'Fused ds1 r -> (# eta_X1, r #) }
lvl_smzi
  = \ ds eta_X1 ->
      case ds of { Tuple'Fused ds1 r -> (# eta_X1, r #) }
drainN_sncf
  = \ value eta_B0 s ->
      let {
        fstep_snbZ
          = \ s1 _ s ->
              case s1 of { Tuple'Fused i r ->
              case i of { I# x ->
              let { i1_sn5a = +# x 1# } in
              case value of { I# y ->
              case <# i1_sn5a y of {
                __DEFAULT -> (# s, $WDone () #);
                1# -> (# s, $WPartial (Tuple'Fused (I# i1_sn5a) ()) #)
              }
              }
              }
              } } in
      let {
        step2
          = (\ @p _ eta3 s ->
               case eta_B0 of { I# x ->
               case value of { I# y ->
               case eta3 of wild { I# x ->
               case ># x (+# x y) of {
                 __DEFAULT -> (# s, Yield wild (I# (+# x 1#)) #);
                 1# -> (# s, Stop #)
               }
               }
               }
               })
            `cast` <Co:13> :: ... } in
      case value of { I# x ->
      join {
        $j_sncc ipv ipv1
          = join {
              $j_sn4m ipv ipv1
                = case ipv1 of {
                    Left ds ->
                      case ds of { Fold @s_i7iN ds1 initial ds2 final ->
                      case (initial `cast` <Co:4> :: ...) ipv of { (# ipv, ipv1 #) ->
                      case ipv1 of {
                        Partial s1 -> ((final s1) `cast` <Co:2> :: ...) ipv;
                        Done ds3 ->
                          case error
                                 ((PushCallStack
                                     (build (\ @b -> unpackFoldrCString# "error"#))
                                     (SrcLoc
                                        (build
                                           (\ @b ->
                                              unpackFoldrCString# "streamly-core-0.4.0-inplace"#))
                                        (build
                                           (\ @b ->
                                              unpackFoldrCString#
                                                "Streamly.Internal.Data.Stream.Type"#))
                                        (build
                                           (\ @b ->
                                              unpackFoldrCString#
                                                "src/Streamly/Internal/Data/Stream/Type.hs"#))
                                        (I# 514#)
                                        (I# 30#)
                                        (I# 514#)
                                        (I# 35#))
                                     EmptyCallStack)
                                  `cast` <Co:4> :: ...)
                                 (build
                                    (\ @b -> unpackFoldrCString# "foldBreak: unreachable state"#))
                          of {}
                      }
                      }
                      };
                    Right res -> case res of { (b1, ds1) -> (# ipv, b1 #) }
                  } } in
            case ipv1 of {
              Partial fs ->
                letrec {
                  go_sncb
                    = \ ds fs1 st eta_X1 ->
                        case ds of { __DEFAULT ->
                        case fs1 of fs2 { Tuple'Fused ipv ipv ->
                        case eta_B0 of { I# x ->
                        case st of { I# x ->
                        case ># x (+# x x) of {
                          __DEFAULT ->
                            case ipv of { I# x ->
                            let { i1_sn5a = +# x 1# } in
                            case <# i1_sn5a x of {
                              __DEFAULT ->
                                (# eta_X1, Right ((), UnStream step2 (I# (+# x 1#))) #);
                              1# ->
                                go_sncb SPEC (Tuple'Fused (I# i1_sn5a) ()) (I# (+# x 1#)) eta_X1
                            }
                            };
                          1# ->
                            (# eta_X1,
                               Left
                                 (Fold
                                    (fstep_snbZ `cast` <Co:15> :: ...)
                                    ((\ s -> (# s, $WPartial fs2 #)) `cast` <Co:7> :: ...)
                                    (lvl_smzi `cast` <Co:8> :: ...)
                                    (lvl_smzj `cast` <Co:8> :: ...)) #)
                        }
                        }
                        }
                        }
                        }; } in
                case go_sncb SPEC fs eta_B0 ipv of { (# ipv, ipv1 #) ->
                jump $j_sn4m ipv ipv1
                };
              Done fb -> jump $j_sn4m ipv (Right (fb, UnStream step2 eta_B0))
            } } in
      case ># x 0# of {
        __DEFAULT -> jump $j_sncc s ($WDone ());
        1# -> jump $j_sncc s ($WPartial (Tuple'Fused (I# 0#) ()))
      }
      }
