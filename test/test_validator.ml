let () =
  assert (Multichain_address.is_valid_address "eth" "0xd8dA6BF26964aF9D7eEd9e03E53415D37aA96045");
  assert (Multichain_address.is_valid_address "trx" "T9yD14Nj9j7xAB4dbGeiX9h8unkKHxuWwb");
  assert (Multichain_address.is_memo_required "xrp");
  assert (not (Multichain_address.is_memo_required "eth"))
