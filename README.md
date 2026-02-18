MATH 313 Final Project
Authors: Matias O’hara, Kate Greif, Grace Anderson

Final Models + Justification

House Data: We have selected the “Bootstrapping Frankenstein Approach” for our final predictive model on the house dataset. When we tested several types of model on these data, including a linear model, KNN, elastic net, trees, bagging, and random forest, we found that this approach resulted in the lowest test set MSE. This approach averages the coefficients of numerous bootstrap samples to determine the best linear model to make predictions. After running this approach on the full dataset.
Glass Data: We chose to go with a pruned tree that has 8 terminal nodes as our final model for the glass dataset. This yields an MSE of 0.2 on our test set which is the same that we got with our original tree with 13 nodes and the pruned tree with 4 nodes. Even though pruning recommended 4 nodes, we went with 8 because it allows for items in the test set to be assigned to a broader range of the “Glass” classifications. 
