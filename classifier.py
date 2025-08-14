
# classifier.py
import joblib

model = joblib.load("pitch_classifier_ultralight_with_hand.joblib")

def predict(X):
    return model.predict(X).tolist()
