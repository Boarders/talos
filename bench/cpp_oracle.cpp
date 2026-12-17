#include <chrono>
#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <fstream>
#include <iostream>
#include <string>
#include <vector>

#include "../reference/simdjson/singleheader/simdjson.h"

static uint64_t fnv1a_u32(const uint32_t* data, size_t n) {
  uint64_t h = 14695981039346656037ULL;
  for (size_t i = 0; i < n; ++i) {
    h ^= static_cast<uint64_t>(data[i]);
    h *= 1099511628211ULL;
  }
  return h;
}

static void bench_file(const char* path, int iters) {
  simdjson::padded_string json;
  auto err = simdjson::padded_string::load(path).get(json);
  if (err) {
    std::cerr << "Failed to load " << path << ": " << err << "\n";
    return;
  }

  const auto& impl = simdjson::get_active_implementation();
  std::unique_ptr<simdjson::internal::dom_parser_implementation> dom_impl;
  err = impl->create_dom_parser_implementation(json.size(), 1024, dom_impl);
  if (err) {
    std::cerr << "Failed to create impl: " << err << "\n";
    return;
  }

  // Warmup & verify
  err = dom_impl->stage1(reinterpret_cast<const uint8_t*>(json.data()), json.size(),
                         simdjson::stage1_mode::regular);
  if (err) {
    std::cerr << "stage1 error: " << err << "\n";
    return;
  }
  size_t n_idx = dom_impl->n_structural_indexes;
  uint64_t hash = fnv1a_u32(dom_impl->structural_indexes.get(), n_idx);

  // Print first 16 indices for debugging
  std::printf("File: %s (%zu bytes, impl=%s)\n", path, json.size(), impl->name().c_str());
  std::printf("  stage1 n_structural_indexes = %zu, fnv1a = 0x%016llx\n",
              n_idx, (unsigned long long)hash);
  std::printf("  first 16 indices:");
  for (size_t i = 0; i < 16 && i < n_idx; ++i) {
    std::printf(" %u", dom_impl->structural_indexes[i]);
  }
  std::printf("\n");

  // Benchmark Stage 1 only
  double best_s1 = 1e9;
  for (int r = 0; r < 5; ++r) {
    auto t0 = std::chrono::steady_clock::now();
    for (int i = 0; i < iters; ++i) {
      err = dom_impl->stage1(reinterpret_cast<const uint8_t*>(json.data()), json.size(),
                             simdjson::stage1_mode::regular);
      if (err) std::abort();
    }
    auto t1 = std::chrono::steady_clock::now();
    double dt = std::chrono::duration<double>(t1 - t0).count();
    if (dt < best_s1) best_s1 = dt;
  }
  double gbps_s1 = (double(json.size()) * iters) / (best_s1 * 1e9);
  std::printf("  C++ simdjson Stage 1: %.2f GB/s (%.3f ms / iter)\n",
              gbps_s1, (best_s1 / iters) * 1000.0);

  // Benchmark full DOM parse (Stage 1 + Stage 2)
  simdjson::dom::parser parser;
  double best_dom = 1e9;
  for (int r = 0; r < 5; ++r) {
    auto t0 = std::chrono::steady_clock::now();
    for (int i = 0; i < iters; ++i) {
      simdjson::dom::element doc;
      err = parser.parse(json).get(doc);
      if (err) std::abort();
    }
    auto t1 = std::chrono::steady_clock::now();
    double dt = std::chrono::duration<double>(t1 - t0).count();
    if (dt < best_dom) best_dom = dt;
  }
  double gbps_dom = (double(json.size()) * iters) / (best_dom * 1e9);
  std::printf("  C++ simdjson DOM (S1+S2): %.2f GB/s (%.3f ms / iter)\n\n",
              gbps_dom, (best_dom / iters) * 1000.0);
}

int main() {
  bench_file("reference/simdjson/jsonexamples/twitter.json", 500);
  bench_file("reference/simdjson/jsonexamples/citm_catalog.json", 200);
  return 0;
}
