const transactionFailure = Symbol("Yoga.Postgres.transactionFailure");

export const transactionErrorImpl = (failure) => {
  const error = new Error("Yoga.Postgres transaction aborted");
  error[transactionFailure] = failure;
  return error;
};

export const transactionFailureImpl = (error) =>
  error?.[transactionFailure] ?? null;
