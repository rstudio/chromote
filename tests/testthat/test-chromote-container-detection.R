test_that("container marker files are detected", {
  root <- withr::local_tempdir()
  expect_false(has_container_marker_file(root = root))

  for (marker in c(
    ".dockerenv",
    ".containerenv",
    file.path("run", ".containerenv"),
    file.path("run", "systemd", "container")
  )) {
    path <- file.path(root, marker)
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    file.create(path)
    expect_true(has_container_marker_file(root = root), label = marker)
    unlink(path)
  }
})

test_that("container environment variables are detected", {
  expect_false(has_container_env_var(container = "", kubernetes = ""))
  expect_true(has_container_env_var(container = "podman", kubernetes = ""))
  expect_true(has_container_env_var(container = "", kubernetes = "10.96.0.1"))

  withr::local_envvar(container = "podman", KUBERNETES_SERVICE_HOST = NULL)
  expect_true(has_container_env_var())

  withr::local_envvar(container = NULL, KUBERNETES_SERVICE_HOST = "10.96.0.1")
  expect_true(has_container_env_var())
})

test_that("cgroup membership indicates a container (cgroup v1 signals)", {
  # Cgroup v2 with a private cgroup namespace: no runtime information.
  expect_false(cgroup_indicates_container("0::/"))

  expect_true(cgroup_indicates_container("12:pids:/docker/abc123"))
  expect_true(cgroup_indicates_container(
    "1:name=systemd:/kubepods/burstable/podxyz"
  ))
  expect_true(cgroup_indicates_container("0::/libpod-abc.scope"))
  expect_true(cgroup_indicates_container("6:cpu:/lxc/abc"))
  expect_false(cgroup_indicates_container(character()))
  expect_false(cgroup_indicates_container(
    "12:pids:/user.slice/user-1000.slice"
  ))
})

test_that("mountinfo indicates a container", {
  host <- c(
    "22 1 0:21 / / rw,relatime - ext4 /dev/sda1 rw",
    "40 22 0:36 / /proc rw,nosuid,nodev,noexec,relatime - proc proc rw"
  )
  expect_false(mountinfo_indicates_container(host))

  docker <- c(
    host,
    "47 22 0:41 / /var/lib/docker/containers/abc123/checkpoints rw - overlay overlay rw"
  )
  expect_true(mountinfo_indicates_container(docker))

  kubernetes <- c(
    host,
    "48 22 0:42 /podxyz /kubelet/pods/podxyz/volumes/... rw - overlay overlay rw"
  )
  expect_true(mountinfo_indicates_container(kubernetes))
})

test_that("is_root_user() detects the root user", {
  local_mocked_bindings(
    effective_user = function() "root",
    .package = "chromote"
  )
  expect_true(is_root_user())

  local_mocked_bindings(
    effective_user = function() "runner",
    .package = "chromote"
  )
  expect_false(is_root_user())
})
