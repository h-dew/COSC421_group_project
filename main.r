# Check for source dataset, and if it exists, ask user if they want to re-clean the set.
# Checks for already-cleaned data if source cannot be found



dataset_path <- "dataset/SouthernInterior_FullData_data.csv"
cleaned_dataset_path <- "dataset/clean/crashes_kel_kam.csv"

if(file.exists(dataset_path)){
	if(file.exists(cleaned_dataset_path)){
		usrin <- NULL
		while(is.null(user_input)){
			usrin <- as.numeric(readline("Clean dataset already exists, do you want to perform cleaning again? \n 0: YES \n 1: NO"))
			if(usrin == 0){
				source("data_cleaning.R", echo = TRUE)
			} else if (usrin == 1){
				break
			} else {
				print("Invalid input!\n")
				usrin <- NULL
			}
		}
	} else {
		print("Cleaning input data!")
		source("data_cleaning.R", echo = TRUE) 
	}
} else {
	print("Could not find input dataset, checking for already-cleaned dataset")
	if(file.exists(cleaned_dataset_path)){
		print("Found cleaned dataset.. using already-cleaned dataset")
	}else{
		stop("No data found, exiting. See /dataset/place_dataset_here.txt")
	}
}

network_path <- "dataset/clean/graphs.rds"

if(file.exists(cleaned_dataset_path)){
	print("Generating graph!")
	source("network.R", echo = TRUE)
}else{
	if(file.exists(network_path)){
		warning("Failed to generate cleaned dataset, but it looks like the graph was already generated. Using that...")
	} else {
		stop("Could not find cleaned dataset to generate network, nor an already-generated network. Exiting...")
	}
}

if(!file.exists(network_path)){
	stop("No graphs file found in dataset/clean/... Something went very wrong. Exiting")
}

source("communities.R", print.eval=TRUE, echo=TRUE)

source("centrality.R", print.eval=TRUE, echo=TRUE)

source("metrics.R", print.eval=TRUE, echo=TRUE)

source("safest_route.R", print.eval=TRUE, echo=TRUE)









