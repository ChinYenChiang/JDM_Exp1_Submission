# Retained from DataCleaning.r; see docs/SOURCE_MANIFEST.csv and the author review diffs.
library(jsonlite)
currentPath = getwd()
# check if the cleaned data path exists, if not create it
if (!dir.exists(paste0(currentPath, "/ExpDataCleaning/jsonData"))) {
    dir.create(paste0(currentPath, "/ExpDataCleaning/jsonData"))
}
ExpDataCleaning = function(ParentPath, RawDataPath = "/jatos_results_data", CleanedDataPath = "/ExpDataCleaning/jsonData", Nround = 50){
    RawPath = paste0(ParentPath, RawDataPath)
    CleanedPath = paste0(ParentPath, CleanedDataPath)
    SsFolderList = list.files(path = RawPath)
    for (SsPath in SsFolderList){
        DataFolderList = list.files(path = paste0(RawPath, "/", SsPath))
        TargetFolder = DataFolderList[length(DataFolderList)]
        dataPath = paste0(RawPath, "/", SsPath, "/", TargetFolder, "/data.txt")
        json_data = fromJSON(dataPath)
        temp = as.data.frame(json_data)
        SubjectID = temp$studyResultId[3]
        condition = strsplit(temp$problem_id[3], split = "_")[[1]][1]
        if (temp$success[1]==TRUE & temp$timeout[1]==FALSE) {
            print(paste0("Participant ", SubjectID, " completed the experiment successfully."))
            print(paste0("Time spent on instructions: ", temp[temp$trial_type == "instructions", "time_elapsed"]))
        } else {
            print(paste0("Participant ", SubjectID, " did not completed the experiment successfully"))
        }

        DF = data.frame(matrix(nrow = Nround+1, ncol = 9))
        colnames(DF) = c("roundOrder", "SubjectID", "condition", "problemID", "RTList", "choiceList", "trialPriceList","StopWeek","StopPrice")
        DF$roundOrder = c("instruction", 1:Nround)
        DF$SubjectID = SubjectID
        DF$condition = condition
        DF[1,"RTList"] = temp[temp$trial_type == "instructions", "time_elapsed"]
        for (i in 1:Nround) {
            trialIndex = temp$trial_number == i
            trialIndex[is.na(trialIndex)] = FALSE
            tempData = tail(temp[trialIndex,], n = 1)
            DF[i+1, "problemID"] = tempData$problem_id
            DF[i+1, "choiceList"] = list(tempData$resList)
            DF[i+1, "trialPriceList"] = list(tempData$trialPriceList)
            DF[i+1, "RTList"] = list(tempData$rtList)
            DF[i+1, "StopWeek"] = length(unlist(tempData$resList))
            DF[i+1, "StopPrice"] = as.numeric(tail(unlist(tempData$trialPriceList), n = 1))
        }
        writeLines(toJSON(DF), paste0(currentPath, CleanedDataPath, "/", SubjectID, ".json"))
    }
}

ExpDataCleaning(ParentPath = currentPath)

