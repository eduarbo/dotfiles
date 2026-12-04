export const CRKBD = {
  is_keyboard: true,
  is_pointing_device: false,
  vendor_id: 18003,
  product_id: 1,
};

export const BEEKEEB = {
  is_keyboard: true,
  is_pointing_device: false,
  vendor_id: 48875,
  product_id: 1,
};

// Flan36 (ZMK) keeps ZMK's default IDs, 0x1D50/0x615E, over both USB and Bluetooth.
export const FLAN36 = {
  is_keyboard: true,
  is_pointing_device: false,
  vendor_id: 7504,
  product_id: 24926,
};
