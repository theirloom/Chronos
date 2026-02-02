
try:
    with open("chronos/models.txt", "r", encoding="utf-16-le") as f:
        print(f.read())
except:
    # Try utf-8 if the previous command didn't output utf-16
    with open("chronos/models.txt", "r", encoding="utf-8") as f:
        print(f.read())
