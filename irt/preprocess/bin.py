import pandas as pd
from pathlib import Path
import math
import numpy as np

# GLOBAL VARIABLES (CHANGE AS NEEDED)
F = 1 # minimum bin size
B = 9 # number of bins to aim for

file_path = "./ADNI/adni_axed.csv"
script_dir = Path(__file__).resolve().parent

def buildFrequency(path, columns, na_values=None): # build frequency table thing for all data
    dataframe = pd.read_csv(path, usecols=columns, na_values=na_values)
    rows = len(dataframe)
    output = {}
    for col in columns: # iterates through columns
        column= dataframe[col]
        na_count = int(column.isna().sum()) # counts NA cells
        codes = column.dropna().value_counts().sort_index() # drops NA, counts rows/code, sorts by code

        keys = [] # list of keys
        for k in codes.index:
            if float(k).is_integer() == True:
                keys.append(int(k))
            else:
                keys.append(float(k))

        counts = dict(zip(keys, codes.astype(int).tolist())) # pairs together codes & their counts

        percents = {} # dict of keys & percentages
        for code, count in counts.items():
            percents[code] = (count / rows) * 100

        output[col] = {
            "rows": rows,
            "na_count": na_count,
            "na_percent": 100 * na_count / rows,
            "counts": counts,
            "percents": percents
        }
    return output

def getCodes(fdict): # list of codes *indexed 0
    codes = []
    for code, percent in fdict["percents"].items():
        codes.append(code)
    return codes

def getTarget(fdict): # target bin value
    target = (100 - fdict["na_percent"]) / B
    return target

def makePercentage(fdict): # list of percentages for each code
    percentage = []
    for code, percent in fdict["percents"].items():
        percentage.append(percent)
    return percentage

def makeSum(percentage): # list of percentage sums up to that *index*. [1] = sum up to 1st code
    sus = []
    sus.append(0)
    for i in percentage:
        nextsum = sus[-1] + i
        sus.append(nextsum)
    return sus

def getCost(i, c, sus, target): # calculates cost
    percent = sus[c] - sus[i]
    if percent < F:
        return math.inf # bin too small not allowed
    if percent >= target and c - i == 1:
        return 0 # no penalty for oversized bin
    else:
        return (percent - target) ** 2 # cost

def makeBest(bins, codes): # initialize best matrix with infinity
    best = np.full((bins + 1, codes + 1), math.inf)
    best[0][0] = 0
    return best

def makeBack(bins, codes): # initialize back matrix with None
    return np.full((bins + 1, codes + 1), None)

def iterateCuts(best, back, ncodes, sus, target): # test all cut points
    for b in range(1, B + 1): # tests each bin count
        for c in range(b, ncodes + 1): # tests each code count (upper right triangular)
            for i in range(b - 1, c): # tests each cut point (cut behind)
                temp = best[b - 1][i] + getCost(i, c, sus, target)
                # previous costs must be most optimal. new bin cost is simply the previous + cost to cut current bin
                if temp < best[b][c]:
                    best[b][c] = temp # should contain best cost for c many codes in b many bins
                    back[b][c] = i # cut point of that best value
    return best, back

def findBins(best, ncodes): # number of bins to use
    small = math.inf
    code = None
    for i in range(1, B + 1):
        cost = best[i][ncodes] # find best cost for n codes in b bins
        if cost == math.inf:
            continue
        if cost < small - 1e-9:
            small = cost
            code = i
        elif abs(cost - small) < 1e-9: # if tied, take more bins
            code = i
    return code

def findCuts(back, start, ncodes, codes): # backtracks to find cut points
    c = ncodes # start with most optimal way to cut max bins
    bins = []
    for i in range(start, 0, -1):
        nextcut = back[i][c]
        bins.append(codes[nextcut:c]) # each list in list has codes of one bin
        c = nextcut # new number of codes remaining. see most optimal way for this combo of codes/bins
    bins.reverse()
    return bins

def readBins(binlist): # reads list of bins into dict of bins
    bindict = {}
    for num, group in enumerate(binlist, start=0):
        for code in group:
            bindict[code] = num
    return bindict

def binColumn(cdict):
    codes = getCodes(cdict)
    ncodes = len(codes)
    t = getTarget(cdict)
    p = makePercentage(cdict)

    sus = makeSum(p)

    best = makeBest(B, ncodes)
    back = makeBack(B, ncodes)
    iterateCuts(best, back, ncodes, sus, t)

    startbin = findBins(best, ncodes)
    if startbin is None:
        return None
    bins = findCuts(back, startbin, ncodes , codes) # array of arrays for bins
    return bins

def makeBinFile(frequency, allbins, output_path): # makes file used for double checking bins before making r script
    with open(output_path, 'w', encoding='utf-8') as file:
        for col, bins in allbins.items():
            cdict = frequency[col]

            if bins is None:
                file.write(f"{col}: no valid binning :(\n")
                continue

            file.write(f"{col}  (NA: {cdict['na_percent']:.2f}%, target: {getTarget(cdict):.2f}%)\n")

            bigtotal = 0
            for num, group in enumerate(bins, start=0):
                total = 0
                for code in group:
                    total = total + cdict["percents"][code]
                bigtotal = bigtotal + total
                file.write(f"bin {num}: {group}  ->  {total:.2f}%\n")
            file.write(f"bins total {bigtotal:.2f}% + NA {cdict['na_percent']:.2f}% = "
                f"{bigtotal + cdict['na_percent']:.2f}%\n\n")

def makeR(allbins, rscript_path):
    blocks = []
    skipped = []
    for col, bins in allbins.items():
        if bins is None:
            skipped.append(col)
            continue
        lines = [f"is.na({col}) ~ NA_real_"]
        for num, group in enumerate(bins, start=0):
            if len(group) == 1:
                lines.append(f"{col} == {group[0]} ~ {num}")
            else:
                lines.append(f"{col} >= {group[0]} & {col} <= {group[-1]} ~ {num}")
        lines.append("TRUE ~ NA_real_")
        body = ",\n    ".join(lines)
        blocks.append(f"{col}B = case_when(\n    {body}\n  )")

    with open(rscript_path, 'w', encoding='utf-8') as file:
        file.write(",\n".join(blocks) + "\n")
        for col in skipped:
            file.write(f"# {col}: no valid binning, left unbinned\n")

# TODO: array of columns to be binned (ex: "NACCMMSE", "MOCA")
data_columns = [<HERE>]

output_path = script_dir / "bincheck.txt"
rscript_path = script_dir / "rbins.txt"

frequency = buildFrequency(file_path, data_columns, na_values=None)
allbins = {col: binColumn(frequency[col]) for col in data_columns}
makeBinFile(frequency, allbins, output_path)

# uncomment this to make the r chunk that can be pasted inside r script after checking bin file distributions
makeR(allbins, rscript_path)




# =====================
# test cases
# =====================

# # Test A: a code below the floor (code 8 = 0.5%, floor is 1%)
# testA = {
#     "percents": {**{code: 11.0 for code in range(8)}, 8: 0.5},
#     "na_percent": 11.5,
# }

# # Test B: a big code in the middle (code 5 = 40%)
# testB = {
#     "percents": {**{code: 3.0 for code in range(5)}, 5: 40.0,
#                  **{code: 3.0 for code in range(6, 11)}},
#     "na_percent": 30.0,
# }

# # Test C: uneven percentages, no NA
# testC = {
#     "percents": dict(enumerate([2, 15, 1.2, 30, 8, 8, 5, 20, 10.8])),
#     "na_percent": 0.0,
# }

# # Test D: trail making test time
# testD = {
#     "percents": dict(enumerate([2.86, 0.05, 0.04, 0.04, 0.03, 0.04, 0.03,
#                                 0.03, 0.04, 0.03, 0.04, 0.03, 0.04, 0.03,
#                                 0.04, 0.04, 0.03, 0.03, 0.03, 0.04, 0.05,
#                                 0.05, 0.04, 0.04, 0.05, 0.05, 0.05, 0.04,
#                                 0.04, 0.04, 0.09, 0.04, 0.05, 0.06, 0.05,
#                                 0.06, 0.05, 0.06, 0.06, 0.05, 0.08, 0.05,
#                                 0.07, 0.07, 0.07, 0.08, 0.07, 0.08, 0.09,
#                                 0.09, 0.11, 0.08, 0.10, 0.09, 0.08, 0.10,
#                                 0.09, 0.09, 0.10, 0.11, 0.15, 0.11, 0.12,
#                                 0.12, 0.13, 0.13, 0.13, 0.15, 0.16, 0.16,
#                                 0.21, 0.16, 0.18, 0.18, 0.17, 0.23, 0.20,
#                                 0.21, 0.24, 0.26, 0.27, 0.26, 0.28, 0.31,
#                                 0.32, 0.34, 0.36, 0.37, 0.39, 0.41, 0.50,
#                                 0.48, 0.52, 0.51, 0.56, 0.62, 0.63, 0.66,
#                                 0.71, 0.72, 0.86, 0.88, 0.93, 0.99, 1.03,
#                                 1.19, 1.13, 1.25, 1.36, 1.43, 1.60, 1.52,
#                                 1.65, 1.78, 1.88, 2.00, 2.04, 2.15, 2.22,
#                                 2.28, 2.49, 2.47, 2.47, 2.41, 2.36, 2.46,
#                                 2.33, 2.27, 2.07, 1.88, 1.77, 1.48, 1.25,
#                                 0.92, 0.72, 0.51, 0.32, 0.19, 0.09, 0.05,
#                                 0.01, 0.01, 0.00, 0.00, 0.00, 0.00, 0.00,
#                                 0.00])),
#     "na_percent": 20.39,
# }

# # Test E: trail making test errors
# testE = {
#     "percents": dict(enumerate([0.01, 0.00, 0.00, 0.00, 0.00, 0.00, 0.00, 0.00, 0.00, 0.00,
#                                 0.00, 0.00, 0.00, 0.00, 0.00, 0.00, 0.01, 0.00, 0.00, 0.00,
#                                 0.01, 0.00, 0.00, 0.00, 0.00, 0.00, 0.00, 0.00, 0.00, 0.01,
#                                 0.01, 0.01, 0.01, 0.01, 0.04, 0.05, 0.13, 0.40, 1.47, 6.99,
#                                 60.44])),
#     "na_percent": 30.39,
# }


# # for testing
# def showBins(cdict):
#     bins = binColumn(cdict)
#     if bins is None:
#         print("no valid binning")
#         return
#     for group in bins:
#         total = sum(cdict["percents"][code] for code in group)
#         print(f"{group}  ->  {total:.2f}%")


# for name, test in [("A", testA), ("B", testB), ("C", testC), ("D", testD), ("E", testE)]:
#     print("Test", name)
#     showBins(test)
#     print()
