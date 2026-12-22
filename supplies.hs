data Month = Jan|Feb|Mar|Apr|May|Jun|Jul|Aug|Sep|Oct|Nov|Dec   deriving (Show, Eq)

type Date = (Int, Month, Int)
type Price = Float
type Quantity = Int

type Supply = (String, Quantity, Price)
--	representing the name of the ingredient, quantity needed of that ingredient, and the total price of the needed quantity

type Delivery = (Date, [Supply]) 
-- date of delivery the restaurant will make and the required supply on that date.
 

data Ingredient = 
    SimpleIngredient String  -- A basic ingredient
  | Recipe String [Ingredient] deriving (Show, Eq) 
  -- An ingredient consisting of other ingredients


data Expense = 
    Item String Price Date              
    -- A single expense item
  | Category String [Expense]     
  -- A category of expenses that could contain expenses or other categories.
  deriving (Show, Eq)
    

ingredient_info :: [(String, Int, Price)]
ingredient_info = [("rice", 20, 1.2), ("apples", 5, 5), ("flour", 1, 0.5), ("eggs",1, 2), ("butter", 3, 12), ("garlic", 11, 4.5), ("salt", 0,0.25), ("pepper", 66,0.75), ("sugar", 7, 6), ("goat_meat", 20, 1.2)]

shopping_list :: [(Date, [Ingredient])]
shopping_list = [((15,Feb,2026),
                    [SimpleIngredient "flour",
                     SimpleIngredient "eggs",
                     SimpleIngredient "rice"]),
                 ((17,Feb,2026),
                    [SimpleIngredient "sugar",
                     SimpleIngredient "butter",
                     SimpleIngredient "flour",
                     SimpleIngredient "flour",
                     (Recipe "dough" [(SimpleIngredient "flour"),
                                      (SimpleIngredient "eggs")])]),
                 ((5,Mar,2026),
                    [SimpleIngredient "salt",
                     SimpleIngredient "pepper",
                     SimpleIngredient "garlic"]) ]
-- Do not submit any code above this line
-- Do not move any data below this line
-- ////////////////////////////////////////////////////////////////////////////////

-- Start your code here

-- Part A

prevMonth :: Month -> (Month, Int)
prevMonth Jan = (Dec, -1)
prevMonth Feb = (Jan, 0)
prevMonth Mar = (Feb, 0)
prevMonth Apr = (Mar, 0)
prevMonth May = (Apr, 0)
prevMonth Jun = (May, 0)
prevMonth Jul = (Jun, 0)
prevMonth Aug = (Jul, 0)
prevMonth Sep = (Aug, 0)
prevMonth Oct = (Sep, 0)
prevMonth Nov = (Oct, 0)
prevMonth Dec = (Nov, 0)

daysInMonth :: Month -> Int
daysInMonth Jan = 31
daysInMonth Feb = 28
daysInMonth Mar = 31
daysInMonth Apr = 30
daysInMonth May = 31
daysInMonth Jun = 30
daysInMonth Jul = 31
daysInMonth Aug = 31
daysInMonth Sep = 30
daysInMonth Oct = 31
daysInMonth Nov = 30
daysInMonth Dec = 31

subtractDays :: Int -> Date -> Date
subtractDays 0 date = date
subtractDays n (d, m, y)
  | d > n = (d - n, m, y)
  | otherwise =
      subtractDays (n - d) (daysInMonth pm, pm, newYear)
      where
        (pm, yearChange) = prevMonth m
        newYear = y + yearChange

getIngredientInfo :: String -> (Int, Price)
getIngredientInfo name = searchInfo name ingredient_info

searchInfo :: String -> [(String, Int, Price)] -> (Int, Price)
searchInfo name [] = error "Ingredient not found"
searchInfo name ((ingName, days, price):t)
  | name == ingName = (days, price)
  | otherwise = searchInfo name t

calculateDeliveryDates :: Date -> [Ingredient] -> [(Date, (String, Price))]
calculateDeliveryDates date [] = []
calculateDeliveryDates date ((SimpleIngredient name):t) =
  (deliveryDate, (name, price)) : calculateDeliveryDates date t
  where
    (days, price) = getIngredientInfo name
    deliveryDate = subtractDays days date

calculateDeliveryDates date ((Recipe recipeName ingredients):t) =
  calculateDeliveryDates date ingredients ++ calculateDeliveryDates date t


-- ////////////////////////////////////////////////////////////////////////////////



-- Part B


summarizeAllDeliveries :: [Date] -> [Delivery]
summarizeAllDeliveries dates =
  sortDeliveries (groupDeliveries (allDeliverySupplies dates))

allDeliverySupplies :: [Date] -> [(Date, Supply)]
allDeliverySupplies [] = []
allDeliverySupplies (d:ds) =
  makeSupplies (calculateDeliveryDates d (findIngredients d shopping_list))
  ++ allDeliverySupplies ds

findIngredients :: Date -> [(Date, [Ingredient])] -> [Ingredient]
findIngredients date [] = []
findIngredients date ((d, ingredients):t)
  | date == d = ingredients
  | otherwise = findIngredients date t

makeSupplies :: [(Date, (String, Price))] -> [(Date, Supply)]
makeSupplies [] = []
makeSupplies ((d, (name, price)):t) =
  (d, (name, 1, price)) : makeSupplies t

groupDeliveries :: [(Date, Supply)] -> [Delivery]
groupDeliveries [] = []
groupDeliveries ((d, supply):t) =
  addDelivery d supply (groupDeliveries t)

addDelivery :: Date -> Supply -> [Delivery] -> [Delivery]
addDelivery d supply [] = [(d, [supply])]
addDelivery d supply ((date, supplies):t)
  | d == date = (date, addSupply supply supplies) : t
  | otherwise = (date, supplies) : addDelivery d supply t

addSupply :: Supply -> [Supply] -> [Supply]
addSupply (name, q, price) [] = [(name, q, price)]
addSupply (name, q, price) ((n, q2, price2):t)
  | name == n = (n, q + q2, price + price2) : t
  | otherwise = (n, q2, price2) : addSupply (name, q, price) t
sortDeliveries :: [Delivery] -> [Delivery]
sortDeliveries [] = []
sortDeliveries ((d, supplies):t) =
  insertDeliverySorted (d, sortSupplies supplies) (sortDeliveries t)

insertDeliverySorted :: Delivery -> [Delivery] -> [Delivery]
insertDeliverySorted delivery [] = [delivery]
insertDeliverySorted (d, supplies) ((d2, supplies2):t)
  | dateLess d d2 = (d, supplies) : (d2, supplies2) : t
  | otherwise = (d2, supplies2) : insertDeliverySorted (d, supplies) t

sortSupplies :: [Supply] -> [Supply]
sortSupplies [] = []
sortSupplies (h:t) = insertSupplySorted h (sortSupplies t)

insertSupplySorted :: Supply -> [Supply] -> [Supply]
insertSupplySorted supply [] = [supply]
insertSupplySorted (name, q, price) ((n, q2, price2):t)
  | name < n = (name, q, price) : (n, q2, price2) : t
  | otherwise = (n, q2, price2) : insertSupplySorted (name, q, price) t


monthNumber :: Month -> Int
monthNumber Jan = 1
monthNumber Feb = 2
monthNumber Mar = 3
monthNumber Apr = 4
monthNumber May = 5
monthNumber Jun = 6
monthNumber Jul = 7
monthNumber Aug = 8
monthNumber Sep = 9
monthNumber Oct = 10
monthNumber Nov = 11
monthNumber Dec = 12

dateLess :: Date -> Date -> Bool
dateLess (d1, m1, y1) (d2, m2, y2)
  | y1 < y2 = True
  | y1 > y2 = False
  | monthNumber m1 < monthNumber m2 = True
  | monthNumber m1 > monthNumber m2 = False
  | d1 < d2 = True
  | otherwise = False


-- ////////////////////////////////////////////////////////////////////////////////


--Part C 


getDeliveryExpenses :: [Delivery] -> Expense
getDeliveryExpenses deliveries =
  Category "Food Supplies" (deliveryItems deliveries)

deliveryItems :: [Delivery] -> [Expense]
deliveryItems [] = []
deliveryItems ((date, supplies):t) =
  supplyItems date supplies ++ deliveryItems t

supplyItems :: Date -> [Supply] -> [Expense]
supplyItems date [] = []
supplyItems date ((name, quantity, price):t) =
  Item name price date : supplyItems date t


-- ////////////////////////////////////////////////////////////////////////////////


--Part D

mostPopularDish :: [String] -> [String]
mostPopularDish [] = []
mostPopularDish list = getMaxDishes counts (getMaxCount counts)
  where
    counts = countAll list

countAll :: [String] -> [(String, Int)]
countAll [] = []
countAll (h:t) =
  addCount h (countAll t)


addCount :: String -> [(String, Int)] -> [(String, Int)]
addCount dish [] = [(dish,1)]
addCount dish ((d,c):t)
  | dish == d = (d,c+1):t
  | otherwise = (d,c) : addCount dish t

getMaxCount :: [(String, Int)] -> Int
getMaxCount [] = 0
getMaxCount ((_,c):t) =
  max c (getMaxCount t)

getMaxDishes :: [(String, Int)] -> Int -> [String]
getMaxDishes [] _ = []
getMaxDishes ((d,c):t) maxC
  | c == maxC = getMaxDishes t maxC ++ [d]
  | otherwise = getMaxDishes t maxC


-- ////////////////////////////////////////////////////////////////////////////////

--Part E

calculateTotalExpenses :: Expense -> Price
calculateTotalExpenses (Item name price date) = price

calculateTotalExpenses (Category name expenses) =
  sum (map calculateTotalExpenses expenses)


-- ////////////////////////////////////////////////////////////////////////////////

--Part F

countCategoryItems :: String -> Expense -> Int
countCategoryItems categoryName (Item _ _ _) = 0

countCategoryItems categoryName (Category name expenses)
  | categoryName == name = countItems expenses
  | otherwise = sum (map (countCategoryItems categoryName) expenses)

countItems :: [Expense] -> Int
countItems [] = 0

countItems ((Item _ _ _):t) =
  1 + countItems t

countItems ((Category _ expenses):t) =
  countItems expenses + countItems t
