package feature_test

import (
	"testing"

	"app/tests"
)

func TestTheAnswersPageDefersEachAnswer(t *testing.T) {
	client := tests.New(t)

	page := client.Get("/answers").AssertOK().AssertInertia("Answers/Index").
		AssertProp("days.0", 1).
		AssertDeferred("day01Test").AssertPropMissing("day01Test").
		AssertDeferred("day01Input").AssertPropMissing("day01Input")

	page.LoadDeferredGroups("day01Test").AssertPropMissing("day01Input")
}
