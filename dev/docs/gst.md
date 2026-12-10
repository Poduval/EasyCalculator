# GST calculator, `gst_calculator()` (planned)

Source labels are defined in [README.md](README.md). Not yet programmed.

## 1. Concept

Goods and Services Tax is an indirect tax on the supply of goods and services, charged on the value of each supply. A registered business collects it on sales and deducts the GST it paid on purchases (input tax credit, ITC), so the tax falls on the value added.

| Supply | Tax charged |
|---|---|
| Within one state | CGST + SGST, each half the rate |
| Within a Union Territory without a legislature | CGST + UTGST, each half the rate |
| Between states, and imports | IGST at the full rate |

Whether a supply is intra-state or inter-state depends on the supplier's location and the **place of supply** (IGST Act). This table is **Unverified** against the Act text.

## 2. Rates

From **22 September 2025** the four main rates were replaced (**Official**, 56th GST Council):

| Rate | Examples (**Official**) |
|---|---|
| Nil / exempt | UHT milk, packaged paneer, Indian breads, individual life and health insurance, 33 lifesaving drugs, exercise books, pencils |
| 5% (merit) | Soap, shampoo, toothpaste, most packaged food, butter, ghee, medicines, tractors, apparel up to ₹2,500 a piece, footwear up to ₹2,500 a pair; hotel rooms up to ₹7,500 a day and salons, gyms and yoga (without ITC) |
| 18% (standard) | Cement, air conditioners, TVs, dishwashers, small cars, motorcycles up to 350cc, buses, trucks, auto parts, apparel and footwear above ₹2,500, coal |
| 40% (de-merit) | Aerated and caffeinated beverages, larger cars, motorcycles above 350cc, yachts, casinos, betting, lottery, online money gaming, IPL admission |

- Tobacco products and pan masala moved later. From 1 February 2026 they are mostly at 40% (bidi 18%), compensation cess ended, and some are valued on retail sale price (**Secondary**).
- Special rates such as 3% (gold, jewellery) and 0.25% (rough diamonds) also exist (**Unverified**).
- The 57th GST Council (October 2026) recommended mainly process changes and left the main rate structure alone (**Official**). Council recommendations have no legal force until notified.

The tables above are examples, not a rate finder. The legal rate depends on the HSN (goods) or SAC (services) code, the notification in force and its conditions.

## 3. Formulas

For rate `r` (18% is 0.18):

| Direction | Formula |
|---|---|
| Add GST to a price | `gst = value * r`; `total = value * (1 + r)` |
| Extract GST from an inclusive price | `value = total / (1 + r)`; `gst = total - value` |
| Intra-state split | `cgst = sgst = gst / 2` |

### Value of supply (CGST Act s.15, **Unverified**)

Normally the price actually paid. It includes other taxes (not GST), incidental charges such as packing and commission, late-payment interest or fees, and non-government subsidies linked to price. It excludes discounts recorded on the invoice.

### Rounding (s.170, **Unverified**)

Tax payable is rounded to the nearest rupee, with 50 paise rounded up.

### Worked examples

| Case | Result |
|---|---|
| Add 18% to ₹10,000, intra-state | CGST ₹900 + SGST ₹900; total ₹11,800 |
| Same, inter-state | IGST ₹1,800; total ₹11,800 |
| Extract 18% from ₹11,800 | Value ₹10,000; GST ₹1,800 |
| Extract 5% from ₹1,000 | Value ₹952.38; GST ₹47.62 (CGST ₹23.81 + SGST ₹23.81) |

## 4. Related rules, for later features (all **Unverified**)

| Topic | Rule |
|---|---|
| Registration threshold | Turnover ₹40L for goods, ₹20L for services; lower in some special category states |
| Composition scheme | Turnover up to ₹1.5Cr (₹75L in some states): 1% manufacturers and traders, 5% restaurants. Service providers up to ₹50L: 6% |
| ITC set-off | Use IGST credit first. CGST credit pays CGST then IGST; SGST credit pays SGST then IGST. CGST and SGST credits never offset each other |
| Late payment | Interest 18% a year (s.50); late fee for late returns (s.47) |

## 5. Suggested design

**First version:** add or extract GST for a vector or data frame.

| Input | Notes |
|---|---|
| `amount` | Required |
| `rate` | Required, in percent. Do not guess it from an item name |
| `inclusive` | Default `FALSE` |
| `supply_type` | `"intra"` (default) or `"inter"` |

Output: `taxable_value`, `cgst`, `sgst`, `igst`, `gst_value`, `total`, with a class and print method like `tax_payable()`.

- Hold allowed rates in a data table with `effective_from` and `effective_to`, so older invoices can still be computed.
- Warn on a rate that is not in the table.
- Keep full precision per line and make rupee rounding an explicit option.
- Leave HSN lookup, ITC, composition and returns for later.

## 6. Sources

**Official**
- [56th GST Council press release, 3 September 2025](https://gstcouncil.gov.in/sites/default/files/2025-09/press_release_press_information_bureau_0.pdf)
- [57th GST Council press release, 8 October 2026](https://gstcouncil.gov.in/sites/default/files/2026-10/press_release_0.pdf)
- [CBIC GST Acts](https://cbic-gst.gov.in/gst-acts.html) (use to verify the **Unverified** items)

**Secondary**
- [Tobacco rates from 2026 (TaxGuru)](https://taxguru.in/goods-and-service-tax/tobacco-tax-overhaul-2026-gst-raised-40-percent-rsp-based-valuation-introduced.html)
- [GST rate on tobacco (ClearTax)](https://cleartax.in/s/impact-of-gst-rate-on-the-tobacco-industry)
