open Lmdb

let test_file = "/tmp/lmdb_bench.db"

let benchmark env repeat =
  let errors = ref 0 in

  let bench name conv_key conv_val key value n =
    let map = Map.(create Nodup ~key:conv_key ~value:conv_val) env ~name in
    let bench map cycles =
      let open Map in
      for i=0 to cycles-1 do
        add map (key i) (value i)
      done;
      for i=0 to cycles-1 do
        let v = get map (key i) in
        if (v <> value i)
        then incr errors;
      done;
      drop ~delete:false map;
    in
    name, bench map, n
  in

  let open Benchmark in
  let samples =
    let n = 100 in
    throughputN ~repeat 1
      [ bench "string"   Conv.string   Conv.string string_of_int string_of_int n
      ; bench "int32_be" Conv.int32_be Conv.string Int32.of_int string_of_int n
      ; bench "int32_le" Conv.int32_le Conv.string Int32.of_int string_of_int n
      ; bench "int64_be" Conv.int64_be Conv.string Int64.of_int string_of_int n
      ; bench "int64_le" Conv.int64_le Conv.string Int64.of_int string_of_int n
      ]
  in
  tabulate samples;
  !errors

let () =
  let argv, mod_crypto =
    let argv = Array.to_seq Sys.argv in
    let crypto_module = Seq.find (String.ends_with ~suffix:".lm") argv
    and argv =
      argv |> Seq.filter (Fun.compose not (String.ends_with ~suffix:".lm"))
      |> Array.of_seq
    in
    ( argv
    , crypto_module |> Option.map @@ fun crypto_module ->
      ( Mdb.mod_load crypto_module "MDB_crypto"
      , "ganz geheimer Schlüssel" ))
  in
  let n =
    if Array.length argv = 2
    then int_of_string @@ argv.(1)
    else 1
  in
  let env =
    Env.create Rw
      ?mod_crypto
      ~flags:Env.Flags.(no_subdir + write_map + no_sync + no_lock + no_mem_init)
      ~map_size:104857600
      ~max_maps:10
      test_file
  in
  assert (benchmark env n = 0);
  Sys.remove test_file
