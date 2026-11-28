# grpcurl-mode

Wrapper mode around grpcurl to make interacting with GRPC APIs easy.

The implementation heavily draws from [restclient-mode](https://github.com/xshyamx/restclient-mode) which is in the public domain.

# Test server

Install golang. On OS X :

```
brew install golang
```

Then run the server. From the `test-server` folder :

```
go mod tidy
go run main.go
```

If you make changes to `api/v1/service.proto`, you'll need to regenerate the corresponding code. First install the dependencies. On OS X :

```
brew install protobuf protobuf-gen-go protobuf-gen-go-grpc
```

Then, from the `test-server` folder, run `protoc` to regenerate files :

```
mkdir gen
protoc --go_out=gen --go_opt=paths=source_relative --go-grpc_out=gen --go-grpc_opt=paths=source_relative test-api/service.proto
```

# License

Public domain.
