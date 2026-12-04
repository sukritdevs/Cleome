# Cleome — deployment.
#
# This app deploys via a self-hosted Dockerfile to a Hugging Face Space
# (see Dockerfile, deploy/check_deps.R, .github/workflows/deploy-hf.yml) —
# NOT via golem::add_dockerfile() or rstudioconnect/shinyapps.io, which is
# what a fresh golem::create_golem() project's 03_deploy.R normally
# scaffolds. There is no separate deploy step to run from R here beyond
# what CI already does.

# Local smoke test of the exact container that ships:
#   docker build -t cleome .
#   docker run -p 7860:7860 cleome
#   open http://localhost:7860

# CI (.github/workflows/deploy-hf.yml) pushes this Dockerfile's build to the
# configured Hugging Face Space on every push to main. Keep HF_USER/HF_SPACE
# in that workflow file current; there is no manual step needed here beyond
# that.
