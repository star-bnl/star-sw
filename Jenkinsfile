def bash(String script) {
  sh """#!/usr/bin/env bash
set -euxo pipefail
${script}
"""
}

def checkedOut() {
  checkout scm
  bash '''
git rev-parse HEAD
git status --short
'''
}

def safeName(String value) {
  return value.replaceAll(/[^A-Za-z0-9_.-]/, '-')
}

def hasCiRelevantChanges() {
  if (!env.CHANGE_ID?.trim() || !env.CHANGE_TARGET?.trim()) {
    return true
  }

  def result = sh(
    script: '''#!/usr/bin/env bash
set -euo pipefail

target_ref="refs/remotes/origin/${CHANGE_TARGET}"
git rev-parse --verify "${target_ref}^{commit}" >/dev/null
changed_paths="$(git diff --name-only "${target_ref}...HEAD")"
ci_relevant=false

while IFS= read -r path; do
  [[ -z "${path}" ]] && continue

  case "${path}" in
    .github/workflows/*)
      ci_relevant=true
      ;;
    .github/*|docs/*)
      ;;
    *)
      ci_relevant=true
      ;;
  esac
done <<< "${changed_paths}"

[[ "${ci_relevant}" == true ]]
''',
    returnStatus: true
  )

  if (result > 1) {
    error("Could not compare pull request ${env.CHANGE_ID} with ${env.CHANGE_TARGET}")
  }
  return result == 0
}

def imageTag(String starBase, String compiler) {
  return "${env.IMAGE_PREFIX}:${safeName("${env.BUILD_TAG}-${starBase}-${compiler}")}"
}

def prepareDocker() {
  bash '''
command -v docker
docker --version
docker buildx version
docker buildx use default || true
docker buildx inspect default --bootstrap || docker buildx inspect --bootstrap
docker pull "${TEST_DATA_IMAGE}"
'''
}

def buildImage(String starBase, String compiler) {
  withEnv(["STAR_BASE=${starBase}", "COMPILER=${compiler}", "IMAGE_TAG=${imageTag(starBase, compiler)}"]) {
    bash '''
mode=plain
if [[ -n "${CHANGE_ID:-}" ]]; then
  mode=pr
  export PR_NUMBER="$CHANGE_ID"
  unset CONS_REVISION
  if [[ "${CHANGE_TARGET:-}" == main ]]; then
    CONS_REVISION=$(git rev-parse --verify refs/remotes/origin/main)
    export CONS_REVISION
  fi
fi
bash ci/build-star.sh "$mode" "$STAR_BASE" "$COMPILER" --tag "$IMAGE_TAG" --load
'''
  }
}

def removeImage(String starBase, String compiler) {
  withEnv(["IMAGE_TAG=${imageTag(starBase, compiler)}"]) {
    bash '''
docker image rm "${IMAGE_TAG}" >/dev/null 2>&1 || true
'''
  }
}

// The shell EXIT trap is the fast path; post cleanup also covers interrupted tests.
// Restrict removal to this build so concurrent PRs keep their containers and data.
def cleanupContainers() {
  withEnv(["CI_BUILD_ID=${env.BUILD_TAG}"]) {
    bash '''
containers="$(docker ps -aq --filter "label=org.star.bnl.ci-build=${CI_BUILD_ID}")"
if [[ -n "${containers}" ]]; then
  docker rm -fv ${containers}
fi
'''
  }
}

def runExecutest(String testId, String starBase, String compiler) {
  withEnv([
    "TEST_ID=${testId}",
    "CI_BUILD_ID=${env.BUILD_TAG}",
    "STAR_BASE=${starBase}",
    "COMPILER=${compiler}",
    "IMAGE_TAG=${imageTag(starBase, compiler)}",
    "DATA_CONTAINER=${safeName("${env.BUILD_TAG}-${starBase}-${compiler}-${testId}")}"
  ]) {
    bash '''
data_container="star-test-data-${DATA_CONTAINER}"

docker rm -fv "${data_container}" >/dev/null 2>&1 || true
trap 'docker rm -fv "${data_container}" >/dev/null 2>&1 || true' EXIT
docker run --label "org.star.bnl.ci-build=${CI_BUILD_ID}" --name "${data_container}" --volume /star "${TEST_DATA_IMAGE}"

TEST_CMD="$(docker run --rm --label "org.star.bnl.ci-build=${CI_BUILD_ID}" --network host "${IMAGE_TAG}" tests/executest.py -c "${TEST_ID}" --max-events "${TEST_MAX_EVENTS}")"
docker run --rm --label "org.star.bnl.ci-build=${CI_BUILD_ID}" --network host --volumes-from "${data_container}" "${IMAGE_TAG}" \
  sh -c "set -e; MALLOC_CHECK_=3 ${TEST_CMD} 2>&1 | tee log; grep 'Run completed' log"
'''
  }
}

def runRoot5MacroTest(String label, String testId, String compiler, String macroCall, String grepPattern) {
  withEnv([
    "TEST_ID=${testId}",
    "CI_BUILD_ID=${env.BUILD_TAG}",
    "COMPILER=${compiler}",
    "IMAGE_TAG=${imageTag('root5', compiler)}",
    "MACRO_CALL=${macroCall}",
    "GREP_PATTERN=${grepPattern}",
    "DATA_CONTAINER=${safeName("${env.BUILD_TAG}-${label}-${compiler}-${testId}")}"
  ]) {
    bash '''
data_container="star-test-data-${DATA_CONTAINER}"

docker rm -fv "${data_container}" >/dev/null 2>&1 || true
trap 'docker rm -fv "${data_container}" >/dev/null 2>&1 || true' EXIT
docker run --label "org.star.bnl.ci-build=${CI_BUILD_ID}" --name "${data_container}" --volume /star "${TEST_DATA_IMAGE}"

TEST_FILE="$(docker run --rm --label "org.star.bnl.ci-build=${CI_BUILD_ID}" --network host "${IMAGE_TAG}" tests/executest.py "${TEST_ID}" -a fullpath | sed -E 's/\\.(daq|fzd)$/.event.root/')"
TEST_CMD="root4star -b -q -l '${MACRO_CALL}'"
TEST_CMD="${TEST_CMD//\\$TEST_FILE/${TEST_FILE}}"
docker run --rm --label "org.star.bnl.ci-build=${CI_BUILD_ID}" --network host --volumes-from "${data_container}" "${IMAGE_TAG}" \
  sh -c "set -e; ${TEST_CMD} 2>&1 | tee log; grep '${GREP_PATTERN}' log"
'''
  }
}

def branchesFor(List values, Closure body) {
  def branches = [:]
  values.each { value ->
    def item = value
    branches[item.toString()] = { body(item) }
  }
  return branches
}

def roundRobinShards(List values, int shardCount) {
  def shards = (0..<Math.max(1, Math.min(shardCount, values.size()))).collect { [] }
  values.eachWithIndex { value, index ->
    shards[index % shards.size()] << value
  }
  return shards
}

pipeline {
  agent any

  options {
    timestamps()
    skipDefaultCheckout(true)
    disableConcurrentBuilds(abortPrevious: true)
  }

  environment {
    IMAGE_PREFIX = 'ghcr.io/star-bnl/star-sw'
    TEST_DATA_IMAGE = 'ghcr.io/star-bnl/star-test-data:v7'
    TEST_MAX_EVENTS = '20'
    TEST_WORKERS_PER_ENV = '3'
    CI_RELEVANT_CHANGES = 'true'
  }

  stages {
    stage('Checkout') {
      steps {
        script {
          checkedOut()
          env.CI_RELEVANT_CHANGES = hasCiRelevantChanges() ? 'true' : 'false'
          if (env.CI_RELEVANT_CHANGES == 'false') {
            echo 'Only documentation or non-workflow .github files changed; skipping Docker build and tests.'
          }
        }
      }
    }

    stage('Build Docker Images') {
      when {
        expression { env.CI_RELEVANT_CHANGES == 'true' }
      }
      steps {
        script {
          prepareDocker()

          def builds = branchesFor(['root5-gcc485', 'root5-gcc11', 'root6-gcc485', 'root6-gcc11']) { combo ->
            def parts = combo.split('-')
            buildImage(parts[0], parts[1])
          }
          parallel builds
        }
      }
    }

    stage('Test') {
      when {
        expression { env.CI_RELEVANT_CHANGES == 'true' }
      }
      steps {
        script {
          def testIds = '10,11,22,23,24,29,30,31,32,33,34,35,36,37,38,39,40,41,42,43,44,45,46,47,48,49,50,51,52,53,54,55,56,57,59,60,76,77,78,90,91,92,101,102,103,104,105,106,107,108,109,110,111,112,113,114,115,116,117,118,119,120,121,122,123,124,125'.split(',') as List
          def testGroups = branchesFor(['root5-gcc485', 'root6-gcc485']) { envName ->
            def parts = envName.split('-')
            // Two test environments run together, so three shards each caps this stage at six tests.
            def testShards = roundRobinShards(testIds, env.TEST_WORKERS_PER_ENV.toInteger())
            def tests = branchesFor((0..<testShards.size()).collect { "worker-${it + 1}" }) { workerName ->
              def workerIndex = workerName.split('-')[1].toInteger() - 1
              testShards[workerIndex].each { testId ->
                runExecutest(testId, parts[0], parts[1])
              }
            }
            parallel tests
          }
          parallel testGroups
        }
      }
    }

    stage('ROOT5 test doEvents') {
      when {
        expression { env.CI_RELEVANT_CHANGES == 'true' }
      }
      steps {
        script {
          def tests = branchesFor(['102-gcc485', '102-gcc11', '121-gcc485', '121-gcc11', '122-gcc485', '122-gcc11']) { combo ->
            def parts = combo.split('-')
            runRoot5MacroTest(
              'doEvents',
              parts[0],
              parts[1],
              'StRoot/macros/analysis/doEvents.C(' + env.TEST_MAX_EVENTS + ', "$TEST_FILE")',
              '<StIOMaker::Finish> IO:'
            )
          }
          parallel tests
        }
      }
    }

    stage('ROOT5 test find vertex') {
      when {
        expression { env.CI_RELEVANT_CHANGES == 'true' }
      }
      steps {
        script {
          def tests = branchesFor(['102-gcc485', '102-gcc11', '121-gcc485', '121-gcc11', '122-gcc485', '122-gcc11']) { combo ->
            def parts = combo.split('-')
            runRoot5MacroTest(
              'find-vertex',
              parts[0],
              parts[1],
              'StRoot/macros/analysis/find_vertex.C("$TEST_FILE", ' + env.TEST_MAX_EVENTS + ')',
              '<StIOMaker::Finish> StIO:'
            )
          }
          parallel tests
        }
      }
    }
  }

  post {
    always {
      echo "Build finished: ${currentBuild.currentResult}"
      echo "Branch: ${env.BRANCH_NAME ?: 'unknown'}"
      echo "Pull request: ${env.CHANGE_ID ?: 'none'}"
      script {
        // Report cleanup failures without skipping the remaining image cleanup.
        catchError(buildResult: 'FAILURE', stageResult: 'FAILURE') {
          cleanupContainers()
        }
        ['root5-gcc485', 'root5-gcc11', 'root6-gcc485', 'root6-gcc11'].each { combo ->
          def parts = combo.split('-')
          removeImage(parts[0], parts[1])
        }
      }
    }
  }
}
