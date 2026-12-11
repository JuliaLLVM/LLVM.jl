# for the CI jobs that use libLLVMGPU (LLVMGPU_jll) from the active environment: write the
# path of the library to $GITHUB_ENV as `LLVM_TEST_LIBRARY`, and whether it can be used with
# this checkout of LLVM.jl as `LLVMGPU_CURRENT`. its LLVMExtra is built from a release of
# LLVM.jl, so it can't when LLVMExtra has changed since: that needs a new build of the JLL.
# comparing with that revision needs the git history (`fetch-depth: 0` when checking out).

using LLVMGPU_jll

# the README lists the sources of the build, including the LLVM.jl revision
readme = read(joinpath(pkgdir(LLVMGPU_jll), "README.md"), String)
m = match(r"LLVM\.jl\.git \(revision: `([0-9a-f]+)`\)", readme)
m === nothing && error("Could not find the LLVM.jl revision of LLVMGPU_jll")
revision = m[1]

repo = dirname(@__DIR__)
current = success(`git -C $repo diff --quiet $revision HEAD -- deps/LLVMExtra`)
current || println("::notice::LLVMExtra has changed since LLVMGPU_jll was built (from LLVM.jl $revision), so the tests with libLLVMGPU are skipped until the JLL is rebuilt.")

open(ENV["GITHUB_ENV"], "a") do io
    println(io, "LLVM_TEST_LIBRARY=", LLVMGPU_jll.libLLVMGPU)
    println(io, "LLVMGPU_CURRENT=", current)
end
