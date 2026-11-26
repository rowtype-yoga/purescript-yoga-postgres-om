package ffi

import "github.com/i-am-the-slime/iris-go/exception"

// TransactionErrorImpl carries a transaction's Om failure through Aff as an Error.
func TransactionErrorImpl(failure any) exception.Error {
	return exception.Error{Message: "Yoga.Postgres transaction aborted", Payload: transactionFailure{failure}}
}

func TransactionFailureImpl(err exception.Error) *any {
	carried, ok := err.Payload.(transactionFailure)
	if !ok {
		return nil
	}
	return &carried.failure
}

type transactionFailure struct{ failure any }
