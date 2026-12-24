MINISTACK ?= ministack
PARCELS_PORT ?= 4566
endpoint = http://127.0.0.1:$(PARCELS_PORT)
lambda = aws --no-sign-request --endpoint-url $(endpoint) --region us-east-1 --no-cli-pager lambda

.PHONY: stack deploy update test
stack:
	BIND_HOST=127.0.0.1 MINISTACK_HOST=127.0.0.1 GATEWAY_PORT=$(PARCELS_PORT) \
	  SERVICES=lambda IOT_MTLS_ENABLED=0 PERSIST_STATE=0 "$(MINISTACK)"

app.zip: app.py
	python3 -m zipfile -c $@ $<

deploy: app.zip
	$(lambda) create-function --function-name parcels --runtime python3.12 \
	  --handler app.handler --role arn:aws:iam::000000000000:role/local \
	  --zip-file fileb://app.zip --query FunctionName --output text
	@url=$$($(lambda) create-function-url-config --function-name parcels \
	  --auth-type NONE --query FunctionUrl --output text) && \
	  id=$${url#https://} && echo "$(endpoint)/_aws/lambda-url/$${id%%.*}" > .url

update: app.zip
	$(lambda) update-function-code --function-name parcels --zip-file fileb://app.zip \
	  --query FunctionName --output text
	$(lambda) wait function-updated --function-name parcels

test: .url
	python3 -m unittest -v

# Send only a verifier to MiniStack. Keep the bearer token out of argv and .url.
.PHONY: issue rotate configure-dispatch dispatch
issue:
	atty secret add staging/dispatch -- openssl rand -hex 32
	$(MAKE) configure-dispatch

rotate:
	atty secret update staging/dispatch -- openssl rand -hex 32
	$(MAKE) configure-dispatch

configure-dispatch:
	@token=$$(atty secret get staging/dispatch) && test -n "$$token" && \
	  digest=$$(printf '%s' "$$token" | openssl dgst -sha256 -r | cut -d' ' -f1) && \
	  test "$${#digest}" = 64 && \
	  $(lambda) update-function-configuration --function-name parcels \
	    --environment "Variables={DISPATCH_TOKEN_SHA256=$$digest}" --query FunctionName --output text
	$(lambda) wait function-updated --function-name parcels

dispatch: .url
	@url=$$(cat .url); case "$$url" in "$(endpoint)/_aws/lambda-url/"*) ;; *) exit 1;; esac; \
	  token=$$(atty secret get staging/dispatch) && test -n "$$token" && \
	  printf 'Authorization: Bearer %s\n' "$$token" | curl --disable --noproxy '*' -fsS --header @- "$$url/dispatch"
