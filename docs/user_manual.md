# User Manual

## Getting started
1. Open the app. The **landing page** explains the project.
2. Click **Login** and enter your email and password. Or click **Get Started** to create a Student account.
3. The top navigation bar shows only the pages your role can use. Your name (top right) opens **My Profile**, **About & Help** and **Log out**.

## Dashboard
Each role has its own dashboard:
- **Admin:** a system overview with users by role, logins today, failed logins, datasets, predictions, a 14-day activity chart, the latest activity log and an academic snapshot.
- **Teachers** see 8 live KPI cards (students, average study hours, average, highest and lowest score, attendance, sleep, assignment completion), three charts, key insights, recent uploads and recent analyses.
- Use the **Filters** sidebar (gender, study-hour range, dataset) to focus on a group. Every number and chart updates.
- **Students** see their latest record, a comparison with the class average, their percentile, and their record history.

## Students (teacher / admin)
- **Add student:** enter the ID, name, gender, department, semester and the first academic record.
- **Select a row**, then use **Edit**, **Add record** or **Delete** (deleting asks for confirmation).
- The lower table shows the selected student's records. Select one to **Edit record** or **Delete record**.
- **CSV / Excel** export all records.

## Datasets (teacher / admin)
1. Click **Browse** and choose a CSV or Excel file (max 5 MB). Use **Download CSV template** to get the right format.
2. Check the tabs: **Preview** (search and filter), **Column types**, **Validation** (missing columns and out-of-range counts) and **Duplicates**.
3. Choose cleaning options and click **Clean data**. The **Cleaning log** lists every change.
4. **Download cleaned CSV** and/or **Save cleaned data to database**. Tick "synthetic" if the data was generated.
5. **Saved datasets** lists uploads. Select one to delete it along with its records.

Tip for the demo: download **Sample file with errors** and upload it to show the cleaning in action.

## Analytics menu (teacher / admin)
- **Exploratory Analysis:** a statistics table for all variables, plus a histogram and box plot for any variable.
- **Visualizations:** 10 interactive charts. Hover for details, drag to zoom, double-click to reset, and use the camera icon to download a PNG.
- **Correlation:** switch between Pearson and Spearman, read the explanation, and see the heatmap and the positive/negative lists.
- **Statistical Analysis:** the H0/H1 test with its decision and explanation, simple and multiple regression, and residual diagnostics. Use **Save results** to store them in the analysis history.
- **Insights:** automatic observations, students who may need support (downloadable list), and unusual patterns.

## Prediction (all roles)
Move the five sliders and click **Predict score**. You get estimates from both models, the expected category, how each input moved the estimate, and the most important variables. Teachers also see test-set accuracy (RMSE, MAE, R²). Predictions are saved to your history.

**A prediction is an estimate, not an exam result.**

## Reports
Choose a report type (students can only choose their own report or a prediction summary) and a format (PDF, HTML, Excel or CSV), then click **Generate & download**. A preview of the tables appears on the right.

## My Profile
Edit your name or email, change your password (you must enter the current one), or log out.

## Admin panel (admin)
- **Users:** add, change role, activate or deactivate, link to a student ID, reset password, delete. You cannot change your own account here.
- **Other tabs:** Access permissions, Datasets, Student records, Analysis history, System activity (log of logins, uploads, edits and exports) and Database (row counts and size).

## StudySense Lab (menu: StudySense Lab)
Students see their own data only. Teachers and admins choose a student from the **Student** box.

1. **Study Pattern DNA:** your learning profile, how it compares with the profile average (radar), and the class map. Teachers can change the number of profiles (k) and see the elbow/silhouette chart.
2. **What-If Simulator:** move the sliders; the gauge shows the simulated estimate against your current estimate. **Reset** returns to your real habits.
3. **Hidden Factor Detector** (teachers): grey dot = correlation alone, purple dot = with other factors held constant. Read the generated insights and the curved-relationship chart.
4. **Anomaly Detector** (teachers): filter by severity/type, click a row for the reason, suggestion and a visual explanation. Treat flags as prompts to talk, not judgements.
5. **Strategy Recommender:** prioritised advice with the reason for each; **Save** stores it in the history.
6. **Digital Twin:** left = real record (read-only), middle = twin sliders, right = twin outcome. Use the goal seeker to see what a target score would take; **Save scenario** keeps it.
7. **Academic Journey:** semester timeline, behaviour changes and a downloadable progress report. Students with fewer than two semesters see a message; no history is invented.
8. **75% Attendance Guardian:** each subject's percentage, how many classes you must attend to reach 75% and how many you can safely miss, plus a planner for the remaining classes. Teachers mark Present/Absent or edit counts; the shortage list shows everyone below 75%.
